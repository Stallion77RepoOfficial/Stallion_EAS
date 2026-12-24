#!/usr/bin/env python3
"""Converts Patricia's data generation text, lines of "FEN | cp | result", into a SBIN dataset."""

from __future__ import annotations

import argparse
from itertools import islice
from pathlib import Path
from typing import Iterable, Iterator

import numpy as np

from files import atomic_json, file_identity, require_file
from options import COUNT, RATE, SHARE, path, run
import sbin_tool
from sbin_tool import Dataset


def read_lines(sources: Iterable[Path]) -> Iterator[tuple[str, float, int]]:
    """FEN, White's result and White's centipawns of every line."""
    for source in sources:
        with source.open(encoding="utf-8") as stream:
            for number, line in enumerate(stream, 1):
                try:
                    fen, cp, result = line.rstrip().split(" | ")
                    yield fen, {"0.0": 0.0, "0.5": 0.5, "1.0": 1.0}[result], int(cp)
                except (KeyError, ValueError):
                    raise ValueError(f"{source}:{number}: 'FEN | cp | 0.0, 0.5 veya 1.0' satırı bekleniyordu") from None


def convert(args: argparse.Namespace) -> None:
    sources = [require_file(path, "Patricia verisi") for path in args.inputs]
    output = sbin_tool.dataset_output(args.output, *sources)
    lines = read_lines(sources)
    seen: set[int] = set()
    parts, duplicates = [], 0
    while len(seen) < args.target:
        lines_left = list(islice(lines, 1 << 16))
        if not lines_left:
            raise RuntimeError(f"Kaynakta yalnızca {len(seen):,}/{args.target:,} farklı konum var.")
        records = sbin_tool.pack_positions(lines_left)
        rows = sbin_tool.new_rows(records, range(len(records)), seen, args.target)
        duplicates += (len(records) if len(seen) < args.target else rows[-1] + 1) - len(rows)
        parts.append(records[rows])
    records = np.concatenate(parts)
    sbin_tool.calibrate_labels(records, 1 - args.cp_weight, args.cp_scale)
    sbin_tool.write_dataset(output, Dataset(records))
    atomic_json(output.with_suffix(".patricia.json"), {
        "sources": [file_identity(source) for source in sources], "output": file_identity(output),
        "positions": len(records), "duplicates": duplicates, "cp_weight": args.cp_weight, "cp_scale": args.cp_scale})
    print(f"{output}: {len(records):,} konum; atlanan duplicate={duplicates:,}")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("inputs", nargs="+", type=path, help="Patricia çıktıları")
    parser.add_argument("--output", type=path, required=True, help="SBIN çıktısı")
    parser.add_argument("--target", type=COUNT, default=500_000, help="konum sayısı")
    parser.add_argument("--cp-weight", type=SHARE, default=0.75, help="etikette CP'nin payı; kalanı oyun sonucu")
    parser.add_argument("--cp-scale", type=RATE, default=150.0, help="10'a 1 kazanma oranına denk gelen CP")
    args = parser.parse_args()
    return run(lambda: convert(args))


if __name__ == "__main__":
    raise SystemExit(main())
