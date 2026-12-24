#!/usr/bin/env python3
"""Stallion datasets: SBIN files of 96-byte positions and their native code.

libstallion_sbin.so (sbin.cpp) is built from the engine's own headers. It packs and
checks positions, selects and labels records, and builds NNUE training batches.
"""

from __future__ import annotations

import argparse
import ctypes
from ctypes import c_bool, c_char_p, c_double, c_float, c_int, c_int64, c_size_t, c_uint64, c_void_p
from functools import lru_cache
from pathlib import Path
import queue
import struct
import threading
from typing import Any, Callable, Iterable, Iterator, NamedTuple, Sequence

import numpy as np

from files import atomic_json, atomic_npy, atomic_path, file_identity, require_file, run_checked, unchanged
from options import path as path_option, run

ROOT = Path(__file__).resolve().parent
OPENINGS = ROOT / "openings.epd"

RECORD = np.dtype([
    ("occupied", "<u8"), ("pieces", "u1", (32,)), ("eval", "<i8"), ("wdl", "<i8"), ("flags", "<i8"),
    ("halfmove", "<i8"), ("fullmove", "<i8"), ("ep_file", "<i8"), ("stored_wdl", "<i8"),
])
FORMAT_VERSION = 3
HEADER = struct.pack("<16sQQ", b"STALLION_SBIN64", FORMAT_VERSION, RECORD.itemsize)

# Bits of a filter mask and slots of the statistics in sbin.cpp.
FILTERS = {"mate": 1, "check": 2, "tactical": 4}
STAT_NAMES = (
    "selected", "invalid", "duplicate", "mate", "check", "tactical", "scanned", "next_offset",
    "endgame", "late_middle", "midgame", "opening", "puzzles", "sacrifices", "sharp", "mirrored",
    "sac1", "sac2", "sac3", "sac4", "sac5", "sac9",
)
PHASES = STAT_NAMES[8:12]


class Engine(NamedTuple):
    """Constants of the engine sources, in the order of sbin_engine_constants."""

    slots: int        # most pieces on a board
    features: int
    hidden: int
    outputs: int
    deep_slice: int   # channels of each side that the deep head reads
    l2: int
    l3: int
    qa: int
    qb: int
    scale: int
    output_weight_max: int
    max_eval: int
    normalization: int  # raw score of 100 UCI centipawns


class CsrBatch(ctypes.Structure):
    """CsrBatch of csr.h."""

    _fields_ = [(name, c_void_p) for name in ("indices", "offsets", "t_bags", "t_offsets", "buckets", "targets")]


def load_library(name: str, signatures: dict[str, tuple[Any, list[Any]]]) -> ctypes.CDLL:
    """A native library of this folder, rebuilt first if its sources changed."""
    run_checked(["make", "-C", ROOT, f"{name}.so"])
    library = ctypes.CDLL(str(ROOT / f"{name}.so"))
    for function, (result, arguments) in signatures.items():
        entry = getattr(library, function)
        entry.restype, entry.argtypes = result, arguments
    return library


def _array(dtype: Any, *flags: str) -> Any:
    return np.ctypeslib.ndpointer(dtype, flags=("C_CONTIGUOUS", *flags))


@lru_cache(maxsize=1)
def native() -> ctypes.CDLL:
    records, records_out = _array(RECORD), _array(RECORD, "WRITEABLE")
    rows, uint8_out, uint64_out = _array(np.int64), _array(np.uint8, "WRITEABLE"), _array(np.uint64, "WRITEABLE")
    library = load_library("libstallion_sbin", {
        "sbin_format_version": (c_int, []),
        "sbin_stat_count": (c_int, []),
        "sbin_engine_constants": (None, [_array(np.int64, "WRITEABLE")]),
        "sbin_king_bucket": (c_int, [c_int]),
        "sbin_pack_fen": (c_bool, [c_char_p, c_float, c_int64, c_void_p]),
        "sbin_unpack_fen": (c_bool, [c_void_p, c_char_p, c_size_t]),
        "sbin_count_valid": (c_size_t, [records, c_size_t]),
        "sbin_screen_batch": (None, [records, c_size_t, c_uint64, uint8_out]),
        "sbin_phases": (None, [records, c_size_t, uint8_out]),
        "sbin_group_keys": (None, [records, c_size_t, uint64_out]),
        "sbin_calibrate_labels": (None, [records_out, c_size_t, c_double, c_double]),
        "sbin_build_batch": (c_int64, [records, c_size_t, rows, c_size_t, c_float, c_uint64,
                                       ctypes.POINTER(CsrBatch)]),
        "sbin_select_base": (c_int64, [records, c_size_t, c_size_t, _array(np.uint64), c_uint64, c_bool,
                                       c_double, records_out, uint64_out]),
        "sbin_select_aggressive": (c_int64, [records, rows, c_size_t, records, c_size_t, c_size_t, c_uint64,
                                             c_double, c_bool, c_uint64, c_bool, c_double, records_out, uint64_out]),
    })
    if (library.sbin_format_version(), library.sbin_stat_count()) != (FORMAT_VERSION, len(STAT_NAMES)):
        raise RuntimeError("sbin.cpp ile sbin_tool.py birbirini tutmuyor.")
    return library


@lru_cache(maxsize=1)
def engine() -> Engine:
    values = np.empty(len(Engine._fields), np.int64)
    native().sbin_engine_constants(values)
    return Engine(*map(int, values))


# Files

class Dataset(NamedTuple):
    """Records with two optional arrays of the same length from files beside them."""

    records: np.ndarray
    groups: np.ndarray | None = None  # .groups.npy: opening family, which stays on one side of a validation split
    kinds: np.ndarray | None = None   # .kinds.npy: 0 replay of a network, 1 teacher label, 2 self-play teacher label


def games_path(path: Path) -> Path:
    """Beside self-play data: seed, first record, record count, result, end and random moves of every game."""
    return path.with_suffix(".sbin.games")


def dataset_output(path: Path, *inputs: Path) -> Path:
    """An output path that ends in .sbin and overwrites none of the inputs."""
    path = path.resolve()
    if path.suffix != ".sbin":
        raise ValueError(f"Veri seti çıktısının uzantısı .sbin olmalı: {path}")
    if path in inputs:
        raise ValueError(f"Çıktı, girdi dosyasının üzerine yazılamaz: {path}")
    return path


def open_records(path: Path) -> np.ndarray:
    """The records of a SBIN file as a read-only view of the file."""
    with path.open("rb") as stream:
        header = stream.read(len(HEADER))
    size = path.stat().st_size - len(HEADER)
    if header != HEADER or size <= 0 or size % RECORD.itemsize:
        raise ValueError(f"Geçersiz SBIN dosyası: {path}")
    return np.asarray(np.memmap(path, RECORD, "r", offset=len(HEADER)))


def read_dataset(path: Path) -> Dataset:
    """All records in memory, checked, with the arrays beside them."""
    records = np.array(open_records(path))
    invalid = len(records) - native().sbin_count_valid(records, len(records))
    if invalid:
        raise ValueError(f"{path}: {invalid:,} geçersiz kayıt.")
    arrays = []
    for name in Dataset._fields[1:]:
        source = path.with_suffix(f".{name}.npy")
        array = np.load(source, allow_pickle=False) if source.is_file() else None
        if array is not None and (array.shape != (len(records),) or array.dtype.kind not in "iu"):
            raise ValueError(f"{source}: her kayıt için bir tamsayı içermeli.")
        arrays.append(array)
    return Dataset(records, *arrays)


def write_records(path: Path, records: np.ndarray) -> None:
    with atomic_path(path) as temporary, temporary.open("wb") as stream:
        stream.write(HEADER)
        records.tofile(stream)


def write_dataset(path: Path, dataset: Dataset) -> None:
    """Checks and writes a dataset, and removes what described an earlier file of this name."""
    if native().sbin_count_valid(dataset.records, len(dataset.records)) != len(dataset.records):
        raise ValueError(f"Geçersiz kayıt üretildi: {path}")
    games_path(path).unlink(missing_ok=True)
    write_records(path, dataset.records)
    for name, array in zip(Dataset._fields[1:], dataset[1:]):
        target = path.with_suffix(f".{name}.npy")
        if array is None:
            target.unlink(missing_ok=True)
        else:
            atomic_npy(target, array)


# Positions

def pack_positions(rows: Sequence[tuple[str, float, int]]) -> np.ndarray:
    """Records of (FEN, White's expected score, White's centipawns) rows."""
    pack = native().sbin_pack_fen
    records = np.zeros(len(rows), RECORD)
    address = records.ctypes.data
    for index, (fen, wdl, cp) in enumerate(rows):
        if not pack(fen.encode(), wdl, np.int64(cp).item(), address + index * RECORD.itemsize):
            raise ValueError(f"Paketlenemeyen konum: {fen} (WDL {wdl})")
    return records


def unpack_fens(records: np.ndarray) -> list[str]:
    unpack = native().sbin_unpack_fen
    records = np.ascontiguousarray(records)
    text = ctypes.create_string_buffer(128)
    fens = []
    for index in range(len(records)):
        if not unpack(records.ctypes.data + index * RECORD.itemsize, text, len(text)):
            raise ValueError(f"Geçersiz kayıt: {index}")
        fens.append(text.value.decode())
    return fens


def load_openings(book: Path) -> list[str]:
    """The positions of an EPD opening book."""
    lines = [line.split() for line in require_file(book, "Açılış kitabı").read_text().splitlines()]
    fens = [" ".join(line[:4]) + " 0 1" for line in lines if line and not line[0].startswith("#")]
    if not fens:
        raise ValueError(f"Açılış kitabında konum yok: {book}")
    return unpack_fens(pack_positions([(fen, 0.5, 0) for fen in fens]))


def black_to_move(records: np.ndarray) -> np.ndarray:
    return (records["flags"] & 1).astype(bool)


def for_white(records: np.ndarray, values: np.ndarray, whole: float = 0) -> np.ndarray:
    """Values of the side to move as White's, or the reverse; expected scores need whole = 1."""
    return np.where(black_to_move(records), whole - values, values)


def filter_mask(names: Iterable[str]) -> int:
    return sum({FILTERS[name] for name in names})


def screen(records: np.ndarray, filters: Iterable[str]) -> np.ndarray:
    """0 for a usable record, else the index in STAT_NAMES of the reason against it."""
    verdicts = np.empty(len(records), np.uint8)
    native().sbin_screen_batch(records, len(records), filter_mask(filters), verdicts)
    return verdicts


def phases(records: np.ndarray) -> np.ndarray:
    """Indices in PHASES."""
    indices = np.empty(len(records), np.uint8)
    native().sbin_phases(records, len(records), indices)
    return indices


def group_keys(records: np.ndarray) -> np.ndarray:
    """Equal for positions that look the same to the network."""
    keys = np.empty(len(records), np.uint64)
    native().sbin_group_keys(records, len(records), keys)
    return keys


def position_keys(fens: Sequence[str]) -> list[int]:
    """group_keys() of positions."""
    return group_keys(pack_positions([(fen, 0.5, 0) for fen in fens])).tolist()


def new_rows(records: np.ndarray, rows: Iterable[int], seen: set[int], limit: int) -> list[int]:
    """The rows whose position `seen` does not hold yet; it takes them up, to at most `limit` positions."""
    keys = group_keys(records).tolist()
    fresh = []
    for row in rows:
        if len(seen) == limit:
            break
        if keys[row] not in seen:
            seen.add(keys[row])
            fresh.append(row)
    return fresh


def calibrate_labels(records: np.ndarray, wdl_lambda: float, cp_scale: float = 400.0) -> None:
    """Sets the labels from the centipawns, blended with the stored result."""
    native().sbin_calibrate_labels(records, len(records), wdl_lambda, cp_scale)


# Selection

def _selection(target: int, select: Callable[[np.ndarray, np.ndarray], int]) -> tuple[np.ndarray, dict[str, int]]:
    out = np.empty(target, RECORD)
    stats = np.zeros(len(STAT_NAMES), np.uint64)
    written = select(out, stats)
    if written < 0:
        raise ValueError("Seçimin başlangıç kaydı veya hedefi geçersiz.")
    return out[:written], dict(zip(STAT_NAMES, map(int, stats)))


def select_base(source: np.ndarray, start: int, quotas: dict[str, int], filters: Iterable[str],
                labels_cp: bool, wdl_lambda: float) -> tuple[np.ndarray, dict[str, int]]:
    """Unique records that fill the quota of each phase, and the statistics."""
    limits = np.array([quotas[name] for name in PHASES], np.uint64)
    return _selection(sum(quotas.values()), lambda out, stats: native().sbin_select_base(
        source, len(source), start, limits, filter_mask(filters), labels_cp, wdl_lambda, out, stats))


def select_aggressive(puzzles: np.ndarray, puzzle_rows: np.ndarray, source: np.ndarray, start: int, target: int,
                      sac_ratio: float, augment_mirror: bool, filters: Iterable[str], labels_cp: bool,
                      wdl_lambda: float) -> tuple[np.ndarray, dict[str, int]]:
    """The given puzzles, then sacrifices and sharp positions of the source, and the statistics."""
    return _selection(target, lambda out, stats: native().sbin_select_aggressive(
        puzzles, puzzle_rows, len(puzzle_rows), source, len(source), start, target, sac_ratio, augment_mirror,
        filter_mask(filters), labels_cp, wdl_lambda, out, stats))


# Training batches

class Batch:
    """Host memory of one sparse training batch; csr.h describes the arrays."""

    def __init__(self, size: int) -> None:
        entries = 2 * size * engine().slots
        self.indices = np.empty(entries, np.int64)
        self.offsets = np.empty(2 * size + 1, np.int64)
        self.t_bags = np.empty(entries, np.int64)
        self.t_offsets = np.empty(engine().features + 1, np.int64)
        self.buckets = np.empty(size, np.int64)
        self.targets = np.empty(size, np.float32)
        self.csr = CsrBatch(*(getattr(self, name).ctypes.data for name, _ in CsrBatch._fields_))
        self.valid = size  # rows before the padding

    def fill(self, records: np.ndarray, rows: np.ndarray, dropout: float, seed: int) -> None:
        if native().sbin_build_batch(records, len(records), rows, len(rows), dropout, seed, self.csr) < 0:
            raise ValueError("Batch satırı veri setinin dışında.")

    def arrays(self) -> tuple[np.ndarray, ...]:
        """The used part of every array, in the order of CsrBatch."""
        entries = self.offsets[-1]
        return self.indices[:entries], self.offsets, self.t_bags[:entries], self.t_offsets, self.buckets, self.targets


def prefetch(size: int, fills: Iterable[Callable[[Batch], None]]) -> Iterator[Batch]:
    """Batches of `size` positions, filled on a background thread. Each is valid until the next one."""
    free: queue.SimpleQueue[Batch | None] = queue.SimpleQueue()
    ready: queue.SimpleQueue[Batch | BaseException | None] = queue.SimpleQueue()
    for _ in range(3):
        free.put(Batch(size))

    def produce() -> None:
        try:
            for fill in fills:
                batch = free.get()
                if batch is None:
                    return
                fill(batch)
                ready.put(batch)
            ready.put(None)
        except BaseException as error:  # raised again in the consumer
            ready.put(error)

    worker = threading.Thread(target=produce, daemon=True)
    worker.start()
    try:
        while (batch := ready.get()) is not None:
            if isinstance(batch, BaseException):
                raise batch
            yield batch
            free.put(batch)
    finally:
        free.put(None)
        worker.join()


def batches(records: np.ndarray, rows: np.ndarray, size: int, *, dropout: float = 0.0, seed: int = 0,
            drop_last: bool = False) -> Iterator[Batch]:
    """The rows in batches of one size; a short last batch is padded and tells its real size in .valid."""
    rows = np.ascontiguousarray(rows, np.int64)

    def filler(number: int, start: int) -> Callable[[Batch], None]:
        def fill(batch: Batch) -> None:
            part = rows[start:start + size]
            batch.valid = len(part)
            batch.fill(records, np.pad(part, (0, size - len(part)), "edge"), dropout, seed + number)
        return fill

    stop = len(rows) - size + 1 if drop_last else len(rows)
    return prefetch(size, (filler(*item) for item in enumerate(range(0, stop, size))))


# Command line

def convert_parquet(source: Path, output: Path) -> None:
    """Packs a Parquet table with fen and wdl columns; any bad row stops it."""
    import pyarrow.parquet as parquet

    source = require_file(source, "Parquet dosyası")
    output = dataset_output(output)
    rows = 0
    with unchanged(source, "Parquet dosyası") as identity, atomic_path(output) as temporary:
        with temporary.open("wb") as stream:
            stream.write(HEADER)
            for table in parquet.ParquetFile(source).iter_batches(columns=["fen", "wdl"]):
                positions = [(fen, float(wdl), 0) for fen, wdl in zip(*(column.to_pylist() for column in table.columns))]
                pack_positions(positions).tofile(stream)
                rows += len(positions)
        if not rows:
            raise ValueError(f"Parquet dosyasında kayıt yok: {source}")
    atomic_json(output.with_suffix(".convert.json"), {
        "source": identity, "output": file_identity(output), "rows": rows})
    print(f"{output}: {rows:,} konum")


def main() -> int:
    parser = argparse.ArgumentParser(description="Parquet konumlarını SBIN veri setine çevirir.")
    commands = parser.add_subparsers(dest="command", required=True)
    convert = commands.add_parser("convert", help="fen ve wdl sütunlu Parquet dosyasını çevir")
    convert.add_argument("--parquet", type=path_option, required=True)
    convert.add_argument("--sbin", type=path_option, required=True)
    args = parser.parse_args()
    return run(lambda: convert_parquet(args.parquet, args.sbin))


if __name__ == "__main__":
    raise SystemExit(main())
