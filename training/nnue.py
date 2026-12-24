"""Engine network files: their tables, the limits the engine puts on them, and its exact arithmetic."""

from __future__ import annotations

import math
from pathlib import Path
import struct
from typing import Any, NamedTuple

import chess
import numpy as np

from files import atomic_path, require_file
import sbin_tool

ENGINE = sbin_tool.engine()
QAB = ENGINE.qa * ENGINE.qb
LN10 = math.log(10.0)  # logit of odds of 10 to 1, which are worth SCALE centipawns


class Table(NamedTuple):
    """One coefficient table of a network file."""

    name: str               # parameter of nnue_model.Model
    shape: tuple[int, ...]  # in the file
    dtype: str
    scale: float            # stored value of a parameter of 1.0
    limit: int              # largest magnitude the engine accepts


# In file order. Networks of format STLNN16 have the base tables only, STLNN2 adds the deep head.
BASE_TABLES = (
    Table("embedding.weight", (ENGINE.features, ENGINE.hidden), "<i2", ENGINE.qa, 32767),
    Table("feature_bias", (ENGINE.hidden,), "<i2", ENGINE.qa, 32767),
    Table("output_weights", (ENGINE.outputs, 2 * ENGINE.hidden), "<i2", ENGINE.qb / LN10, ENGINE.output_weight_max),
    Table("output_biases", (ENGINE.outputs,), "<i2", QAB / LN10, 32767),
)
DEEP_TABLES = (
    # Grouped by four inputs for the engine's dot products: (bucket, inputs / 4, neuron, 4).
    Table("l2_weight", (ENGINE.outputs, ENGINE.deep_slice // 2, ENGINE.l2, 4), "<i1", 64, 127),
    Table("l2_bias", (ENGINE.outputs, ENGINE.l2), "<i4", 128 * 64, 10**9),
    Table("l3_weight", (ENGINE.outputs, ENGINE.l3, ENGINE.l2), "<i1", 64, 127),
    Table("l3_bias", (ENGINE.outputs, ENGINE.l3), "<i4", 128 * 64, 10**9),
    Table("l4_weight", (ENGINE.outputs, ENGINE.l3), "<i2", QAB / (128 * LN10), 32767),
)


def _layout(deep: bool) -> tuple[bytes, tuple[Table, ...]]:
    sizes = (ENGINE.features, ENGINE.hidden, ENGINE.outputs)
    if deep:
        return struct.pack("<8s5q", b"STLNN2", *sizes, ENGINE.l2, ENGINE.l3), BASE_TABLES + DEEP_TABLES
    return struct.pack("<8s3q", b"STLNN16", *sizes), BASE_TABLES


def truncated_division(value: np.ndarray, divisor: int) -> np.ndarray:
    """Integer division as in C++: toward zero."""
    return np.sign(value) * (np.abs(value) // divisor)


def require_arithmetic(tables: dict[str, np.ndarray]) -> None:
    """The proof of nnue_arithmetic_fits() in nnue.h: no position can overflow the engine's integers."""
    for table in _layout("l2_weight" in tables)[1]:
        values = tables[table.name]
        if values.min() < -table.limit or values.max() > table.limit:
            raise OverflowError(f"NNUE katsayıları ±{table.limit} sınırını aşıyor: {table.name}")
    # An accumulator holds at most one feature per square, and one update adds before it subtracts.
    rows, bias = tables["embedding.weight"].reshape(-1, 12, 64, ENGINE.hidden), tables["feature_bias"]
    for start in range(0, ENGINE.hidden, 128):
        part = slice(start, start + 128)
        low = np.minimum(rows[..., part].min(axis=1), 0).sum(axis=1, dtype=np.int64)
        high = np.maximum(rows[..., part].max(axis=1), 0).sum(axis=1, dtype=np.int64)
        if (2 * low + bias[part]).min() < -(1 << 15) or (2 * high + bias[part]).max() >= 1 << 15:
            raise OverflowError("NNUE akümülatörü int16 sınırını aşabilir.")
    for bound in (np.minimum, np.maximum):
        total = bound(tables["output_weights"], 0).sum(axis=1, dtype=np.int64) * ENGINE.qa**2
        units = truncated_division(total, ENGINE.qa) + tables["output_biases"]
        if "l4_weight" in tables:
            units += bound(tables["l4_weight"], 0).sum(axis=1, dtype=np.int64) * 127
        for value in (total, units, units * ENGINE.scale):
            if value.min() < -(1 << 31) or value.max() >= 1 << 31:
                raise OverflowError("NNUE çıkışı int32 sınırını aşabilir.")


class Inference(NamedTuple):
    """The integer values behind one evaluation; the side to move comes first."""

    features: tuple[np.ndarray, np.ndarray]
    accumulator: np.ndarray  # (2, hidden)
    bucket: int
    terms: np.ndarray        # what each channel adds to the output sum
    deep_inputs: np.ndarray  # u8 inputs of the deep head
    deep: int                # result of the deep head, in units of output_biases


class Network:
    """The tables of a network file as views of the file."""

    def __init__(self, path: Path, mode: str = "r") -> None:
        path = require_file(path, "NNUE")
        size = path.stat().st_size
        with path.open("rb") as stream:
            start = stream.read(64)
        for deep in (False, True):
            header, layout = _layout(deep)
            sizes = [math.prod(table.shape) * np.dtype(table.dtype).itemsize for table in layout]
            end = len(header) + sum(sizes)
            if start.startswith(header) and size in (end, _padded(end)):
                break
        else:
            raise ValueError(f"Ağ dosyası motorun düzenine uymuyor ({ENGINE.features}x{ENGINE.hidden}): {path}")
        self.deep = deep
        self.file = np.memmap(path, np.uint8, mode)
        self.tables: dict[str, np.ndarray] = {}
        offset = len(header)
        for table, length in zip(layout, sizes):
            self.tables[table.name] = np.asarray(self.file[offset:offset + length]).view(table.dtype).reshape(table.shape)
            offset += length

    def infer(self, records: np.ndarray, row: int) -> Inference:
        batch = sbin_tool.Batch(1)
        batch.fill(records, np.array([row]), 0.0, 0)
        middle = batch.offsets[1]
        features = batch.indices[:middle], batch.indices[middle:batch.offsets[2]]
        rows, bucket = self.tables["embedding.weight"], int(batch.buckets[0])
        accumulator = np.stack([rows[side].sum(axis=0, dtype=np.int64) for side in features]) + self.tables["feature_bias"]
        clipped = np.clip(accumulator, 0, ENGINE.qa)
        weights = self.tables["output_weights"][bucket].reshape(2, -1)
        inputs = (clipped[:, :ENGINE.deep_slice] ** 2 >> 9).reshape(-1)
        return Inference(features, accumulator, bucket, (clipped**2 * weights).sum(axis=0), inputs,
                         int(self.deep_head(inputs, bucket)) if self.deep else 0)

    def deep_head(self, inputs: np.ndarray, bucket: int) -> np.ndarray:
        """Results of the deep head for its inputs along the last axis."""
        tables = self.tables
        l2 = tables["l2_bias"][bucket] + np.einsum("...ci,cni->...n", inputs.reshape(*inputs.shape[:-1], -1, 4),
                                                  tables["l2_weight"][bucket].astype(np.int64))
        l3 = tables["l3_bias"][bucket] + np.clip(l2 >> 6, 0, 127) @ tables["l3_weight"][bucket].astype(np.int64).T
        return np.clip(l3 >> 6, 0, 127) @ tables["l4_weight"][bucket].astype(np.int64)

    def raw(self, total: np.ndarray, deep: np.ndarray, bucket: int) -> np.ndarray:
        """The engine's raw evaluation for a sum of terms and a result of the deep head."""
        units = truncated_division(total, ENGINE.qa) + int(self.tables["output_biases"][bucket]) + deep
        return np.clip(truncated_division(units * ENGINE.scale, QAB), -ENGINE.max_eval, ENGINE.max_eval)

    def evaluate(self, records: np.ndarray) -> np.ndarray:
        """Raw evaluations for the side to move, equal to those of the engine."""
        inferences = (self.infer(records, row) for row in range(len(records)))
        return np.array([self.raw(inference.terms.sum(), inference.deep, inference.bucket) for inference in inferences],
                        np.int64)


def describe(network: Network) -> dict[str, Any]:
    """Raw evaluations of the starting position without one of Black's pieces, and what the
    parts of the network contribute in 300 openings."""
    odds = {"none": chess.STARTING_FEN}
    for square in (chess.D7, chess.B8, chess.C8, chess.A8, chess.D8):
        board = chess.Board()
        piece = board.remove_piece_at(square)
        odds[chess.piece_name(piece.piece_type)] = board.fen()
    openings = sbin_tool.load_openings(sbin_tool.OPENINGS)[:300]
    values = network.evaluate(sbin_tool.pack_positions([(fen, 0.5, 0) for fen in odds.values()])).tolist()
    records = sbin_tool.pack_positions([(fen, 0.5, 0) for fen in openings])
    inferences = [network.infer(records, row) for row in range(len(records))]
    raw = ENGINE.scale / QAB
    active = np.mean([inference.accumulator > 0 for inference in inferences], axis=(0, 1))
    terms = np.stack([inference.terms for inference in inferences]) * (raw / ENGINE.qa)
    deep = np.array([inference.deep for inference in inferences]) * raw
    inputs, outputs = network.tables["embedding.weight"], network.tables["output_weights"].reshape(-1, ENGINE.hidden)
    return {"piece_odds": dict(zip(odds, values)), "deep_mean": float(deep.mean()), "deep_std": float(deep.std()),
            "blocks": [{
                "channels": f"{part.start}-{part.stop - 1}",
                "input_weight_std": float(inputs[:, part].std(axis=0).mean()),
                "largest_output_weight": float(np.abs(outputs[:, part]).max(axis=0).mean()),
                "active": float(active[part].mean()), "rarely_active": int((active[part] < 0.01).sum()),
                "contribution_std": float(terms[:, part].sum(axis=1).std()),
            } for part in (slice(start, start + 1024) for start in range(0, ENGINE.hidden, 1024))]}


def _padded(size: int) -> int:
    return (size + 63) // 64 * 64


def write_network(path: Path, tables: dict[str, np.ndarray]) -> None:
    """Checks the tables and writes them as an engine network."""
    require_arithmetic(tables)
    header, layout = _layout("l2_weight" in tables)
    with atomic_path(path) as temporary, temporary.open("wb") as stream:
        stream.write(header)
        for table in layout:
            values = tables[table.name]
            if (values.shape, values.dtype) != (table.shape, np.dtype(table.dtype)):
                raise ValueError(f"NNUE tablosunun biçimi yanlış: {table.name}")
            values.tofile(stream)
        stream.write(bytes(_padded(stream.tell()) - stream.tell()))
