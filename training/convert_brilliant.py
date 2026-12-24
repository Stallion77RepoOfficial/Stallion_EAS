#!/usr/bin/env python3
"""Converts a PGN file into a SBIN dataset labelled with game results.

Takes positions around the moves of the BrilliantPly tag, quiet positions spread over the
phases of the game, or both.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ProcessPoolExecutor
import hashlib
import io
from itertools import chain, zip_longest
import math
import os
from pathlib import Path
import re
from typing import Iterator

import chess
import chess.pgn
import numpy as np

from files import atomic_json, file_identity, require_file
from options import COUNT, FRACTION, INDEX, path, run
import sbin_tool
from sbin_tool import Dataset, FILTERS, PHASES

TAG = re.compile(rb'^\[(\w+)\s+"([^"]*)"\]', re.M)
RESULTS = {b"1-0": 1.0, b"0-1": 0.0, b"1/2-1/2": 0.5}
# Positions of one game: most around brilliant moves, and most quiet ones.
LIMITS = {"brilliant": (None, 0), "hybrid": (3, 5), "all": (0, 8)}


def read_games(pgn: Path, start: int, end: int) -> Iterator[bytes]:
    """The games whose first line begins in this part of the file."""
    with pgn.open("rb") as stream:
        stream.seek(start)
        lines: list[bytes] = []
        for line in stream:
            if line.startswith(b"[Event "):
                if lines:
                    yield b"".join(lines)
                    lines.clear()
                if start >= end:
                    return
                lines.append(line)
            elif lines:
                lines.append(line)
            start += len(line)
        if lines:
            yield b"".join(lines)


def spread(count: int) -> Iterator[int]:
    """The indices below count, the middle first and then at ever smaller distances."""
    seen: set[int] = set()
    parts = 1
    while len(seen) < count:
        for part in range(parts):
            index = round((part + 0.5) * (count - 1) / parts)
            if index not in seen:
                seen.add(index)
                yield index
        parts *= 2


def balanced(records: np.ndarray, limit: int) -> np.ndarray:
    """Up to limit records, taken in turn from the opening to the endgame."""
    phase = sbin_tool.phases(records)
    members = (np.flatnonzero(phase == index) for index in reversed(range(len(PHASES))))
    turns = chain.from_iterable(zip_longest(*([rows[index] for index in spread(len(rows))] for rows in members)))
    return records[[row for row in turns if row is not None][:limit]]


def select(raw: bytes, result: float, brilliant: list[int], mode: str) -> np.ndarray:
    """The chosen positions of one game."""
    most_brilliant, most_quiet = LIMITS[mode]
    game = chess.pgn.read_game(io.StringIO(raw.decode("utf-8", "replace")))
    board = game.board()
    around = {ply + offset for ply in brilliant for offset in range(6)}
    last = math.inf if most_quiet else max(around)
    special, quiet = [], []
    for ply, move in enumerate(game.mainline_moves(), 1):
        if ply > last:
            break
        if not board.is_check():
            if ply in around:
                special.append((ply, board.fen()))
            if most_quiet and ply >= 12 and not board.is_capture(move) and not move.promotion:
                quiet.append((ply, board.fen()))
        board.push(move)
    if most_brilliant is not None and len(special) > most_brilliant:
        special = [special[round(part * (len(special) - 1) / (most_brilliant - 1))] for part in range(most_brilliant)]
    taken = {ply for ply, _ in special}
    parts = [[(fen, result, 0) for _, fen in special], [(fen, result, 0) for ply, fen in quiet if ply not in taken]]
    special, quiet = map(sbin_tool.pack_positions, parts)
    return np.concatenate((special, balanced(quiet, most_quiet)))


def convert_part(pgn: Path, start: int, end: int, target: float, min_elo: int,
                 mode: str) -> tuple[np.ndarray, np.ndarray, int, int]:
    """Records and their games from one part of the file, and how many games were read and used."""
    records, groups = [np.empty(0, sbin_tool.RECORD)], []
    read = used = found = 0
    for raw in read_games(pgn, start, end):
        if found >= target:
            break
        read += 1
        tags = dict(TAG.findall(raw))
        result = RESULTS.get(tags.get(b"Result"))
        elos = [int(tags.get(name, b"0")) for name in (b"WhiteElo", b"BlackElo")]
        plies = [int(ply) for ply in re.findall(rb"\d+", tags.get(b"BrilliantPly", b""))]
        if result is None or min(elos) < min_elo or mode == "brilliant" and not plies:
            continue
        chosen = select(raw, result, [] if mode == "all" else plies, mode)
        used += 1
        found += len(chosen)
        records.append(chosen)
        groups.append((int.from_bytes(hashlib.blake2b(raw, digest_size=8).digest(), "little"), len(chosen)))
    keys, lengths = zip(*groups) if groups else ((), ())
    return np.concatenate(records), np.repeat(np.array(keys, np.uint64), lengths), read, used


def convert(args: argparse.Namespace) -> None:
    pgn = require_file(args.pgn, "PGN")
    output = sbin_tool.dataset_output(args.output)
    size = pgn.stat().st_size
    bounds = [size * part // args.workers for part in range(args.workers + 1)]
    parts = [(start + int((end - start) * args.start_pct), end) for start, end in zip(bounds, bounds[1:])]
    # More than the target, because duplicates and tactical positions are removed afterwards.
    share = math.ceil(args.target * (1.15 if args.allow_tactical else 1.65) / args.workers) if args.target else math.inf
    with ProcessPoolExecutor(args.workers) as pool:
        jobs = [pool.submit(convert_part, pgn, start, end, share, args.min_elo, args.mode) for start, end in parts]
        records, groups, read, used = zip(*(job.result() for job in jobs))
    records, groups = np.concatenate(records), np.concatenate(groups)
    found = len(records)
    usable = sbin_tool.screen(records, () if args.allow_tactical else FILTERS) == 0
    records, groups = records[usable], groups[usable]
    quiet = len(records)
    first = np.sort(np.unique(sbin_tool.group_keys(records), return_index=True)[1])
    if not len(first):
        raise RuntimeError(f"{sum(read):,} oyunda uygun konum yok.")
    rows = first[np.random.default_rng(args.seed).permutation(len(first))[:args.target or None]]
    sbin_tool.write_dataset(output, Dataset(records[rows], groups[rows]))
    skipped = {"tactical": found - quiet, "duplicate": quiet - len(first)}
    atomic_json(output.with_suffix(".extract.json"), {
        "source": file_identity(pgn), "output": file_identity(output), "label_source": "game_result",
        **{name: getattr(args, name) for name in ("mode", "min_elo", "target", "start_pct", "allow_tactical", "seed")},
        "games_read": sum(read), "games_used": sum(used), "positions": len(rows), **skipped})
    print(f"{output}: {sum(used):,}/{sum(read):,} oyundan {len(rows):,} konum; atlanan "
          + ", ".join(f"{name}={count:,}" for name, count in skipped.items()))


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--pgn", type=path, required=True, help="oyunlar")
    parser.add_argument("--output", type=path, default=sbin_tool.ROOT / "data" / "brilliant.sbin", help="SBIN çıktısı")
    parser.add_argument("--mode", choices=tuple(LIMITS), default="hybrid",
                        help="brilliant: işaretli hamlelerin çevresi, all: fazlara dengeli sakin konumlar, hybrid: ikisi")
    parser.add_argument("--target", type=INDEX, default=300_000, help="en çok konum sayısı; 0: sınırsız")
    parser.add_argument("--min-elo", type=INDEX, default=2600, help="iki oyuncunun en düşük Elo'su")
    parser.add_argument("--allow-tactical", action="store_true", help="mat, şah ve taktik konumları süzme")
    parser.add_argument("--start-pct", type=FRACTION, default=0.0, help="dosyanın her parçasının atlanan baş kısmı (0-1)")
    parser.add_argument("--workers", type=COUNT, default=os.cpu_count(), help="süreç sayısı")
    parser.add_argument("--seed", type=int, default=42, help="karıştırma tohumu")
    args = parser.parse_args()
    return run(lambda: convert(args))


if __name__ == "__main__":
    raise SystemExit(main())
