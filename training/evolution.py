"""Rounds of self-play, teaching, training and testing that never stop; every winner becomes the main network."""

from __future__ import annotations

from argparse import Namespace
from datetime import datetime
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import time
from typing import Any

import numpy as np

from engines import BINARY, NETWORK, embedded_engine
from files import advisory_lock, atomic_path, file_sha256, require_file
import matches
import sbin_tool
from sbin_tool import Dataset

ROOT = Path(__file__).resolve().parent
CACHE = ROOT / "runs" / "engine-cache"
BOOK_SHARES = {"selfplay": range(2), "test-a": range(2, 6), "test-b": range(6, 10)}  # last digits of the openings' keys
POOL = "teacher.sbin"  # in the export folder: teacher labels of all rounds, which stay true for every network
ENGINE_MEMORY = 450 * 2**20  # bytes of an engine in a match: its copy of the network, the hash table and the search
FAILED_ROUNDS = 2  # in a row, after which the machine and not the network is at fault


class Step:
    """Runs commands of stallion.py until the deadline, each as a process group of its own."""

    def __init__(self, log: Path, hours: float | None) -> None:
        self.log, self.deadline = log, time.monotonic() + hours * 3600 if hours else None

    def __call__(self, command: str, **options: Any) -> bool:
        """The answer of a command; TimeoutExpired at the deadline."""
        words = [sys.executable, "-u", ROOT / "stallion.py", command]
        for name, value in options.items():
            words += [f"--{name.replace('_', '-')}", *([] if value is True else [value])]
        with (self.log.open("a+") as log,
              subprocess.Popen([str(word) for word in words], stdin=subprocess.DEVNULL, stdout=log, stderr=log,
                               start_new_session=True) as process):
            try:
                status = process.wait(self.deadline and max(0, self.deadline - time.monotonic()))
            except BaseException:
                os.killpg(process.pid, signal.SIGKILL)
                raise
        last = (self.log.read_text().splitlines() or [""])[-1]
        print(f"{datetime.now():%H:%M:%S}  {command}: {last}", flush=True)
        if status not in (0, 1):
            raise RuntimeError(f"{command} başarısız oldu ({status}): {last}")
        return status == 0


def _require_memory(concurrency: int) -> None:
    """An error if the engines of a match do not fit; the system would kill some of them in the middle of games."""
    memory = os.sysconf("SC_PAGE_SIZE") * os.sysconf("SC_PHYS_PAGES")
    limit = Path("/sys/fs/cgroup/memory.max")  # of a container
    if limit.is_file() and (text := limit.read_text().strip()) != "max":
        memory = min(memory, int(text))
    if 2 * concurrency * ENGINE_MEMORY > memory:
        raise ValueError(f"{concurrency} eşzamanlı oyun {2 * concurrency * ENGINE_MEMORY / 2**30:.0f} GB bellek ister, "
                         f"{memory / 2**30:.0f} GB var; --concurrency en çok {memory // (2 * ENGINE_MEMORY)} olabilir.")


def _split_book(book: Path, folder: Path, seed: int) -> list[Path]:
    """Separate openings for self-play and for the two tests; those that only swap the colours count as one.

    An opening has the same use in every round, so no test starts from an opening in the pool.
    """
    openings = sbin_tool.load_openings(book)
    unique = list(dict(zip(sbin_tool.position_keys(openings), openings)).items())
    order = np.random.default_rng(seed).permutation(len(unique))
    books = []
    for name, digits in BOOK_SHARES.items():
        books.append(folder / f"{name}.epd")
        matches.write_openings(books[-1], [unique[row][1] for row in order if unique[row][0] % 10 in digits])
    return books


def _merge(*parts: Dataset) -> Dataset:
    """The parts in order; of positions that look the same to the network, the first one stays."""
    records, groups, kinds = (np.concatenate(columns) for columns in zip(*parts))
    rows = np.sort(np.unique(sbin_tool.group_keys(records), return_index=True)[1])
    return Dataset(records[rows], groups[rows], kinds[rows])


def _extend_pool(pool: Path, mistakes: Path, labelled: Path, limit: int, output: Path) -> dict[str, int]:
    """Adds a round's teacher labels to the pool, newest first, and writes the pool with the round's replay rows."""
    data = sbin_tool.read_dataset(labelled)
    taught, replayed = (Dataset(*(column[data.kinds == kind] for column in data)) for kind in (1, 0))
    earlier = [sbin_tool.read_dataset(pool)] if pool.is_file() else []
    merged = Dataset(*(column[:limit] for column in _merge(sbin_tool.read_dataset(mistakes), taught, *earlier)))
    sbin_tool.write_dataset(pool, merged)
    training = _merge(merged, replayed)
    sbin_tool.write_dataset(output, training)
    return {"pool": len(merged.records), "training": len(training.records)}


def _round(args: Namespace, step: Step, folder: Path, seed: int) -> dict[str, Any]:
    """One candidate, from its games to its tests, and what became of it."""
    selfplay, *tests = _split_book(args.book, folder, seed)
    step("datagen", engine=embedded_engine(NETWORK, CACHE), games=args.games, nodes=args.nodes, book=selfplay, seed=seed,
         concurrency=args.concurrency, output=folder / "games.sbin")
    step("label", dataset=folder / "games.sbin", engine=args.teacher, nodes=args.teacher_nodes, limit=args.positions,
         label_calibration="teacher_wdl", replay_ratio=args.replay_ratio, concurrency=args.concurrency,
         device=args.device, output=folder / "labelled.sbin")
    step("mistakes", dataset=folder / "games.sbin", engine=args.teacher, nodes=args.teacher_nodes, target=args.mistakes,
         allow_short_dataset=True, concurrency=args.concurrency, seed=seed % 2**32, output=folder / "mistakes.sbin")
    outcome: dict[str, Any] = {
        "mistakes": json.loads((folder / "mistakes.mistakes.json").read_text())["confirmed"],
        **_extend_pool(args.export / POOL, folder / "mistakes.sbin", folder / "labelled.sbin", args.pool,
                       folder / "train.sbin")}
    candidate = folder / "candidate.nnue"
    step("train", dataset=folder / "train.sbin", resume=NETWORK, epochs=args.epochs, batch_size=args.batch_size, lr=args.lr,
         head_lr=args.head_lr, no_swa=True, seed=seed % 2**32, device=args.device, output=candidate)
    if file_sha256(candidate) == file_sha256(NETWORK):
        return {"result": "eğitim ağı iyileştirmedi", **outcome}
    baseline = embedded_engine(NETWORK, CACHE)
    outcome["candidate"] = file_sha256(candidate)
    promoted = False
    for number, book in enumerate(tests):
        pgn = folder / f"test-{number}.pgn"
        final = {"promote": True, "confirmation": folder / "test-0.json", "eas_gain": args.eas_gain} if number else {}
        promoted = step("match", candidate=candidate, sprt=True, sprt_elo=args.sprt_elo, match_nodes=args.match_nodes,
                        games=2 * len(book.read_text().splitlines()), book=book, seed=seed % 2**31, pgnout=pgn,
                        concurrency=args.concurrency, **final)
        record = json.loads(pgn.with_suffix(".json").read_text())
        outcome[f"test-{number}"] = {name: record[name] for name in ("wins", "losses", "draws", "elo", "sprt")}
        if record["sprt"] != "PASSED":
            break
    both = folder / "test-1.both.eas.json"
    if both.is_file():
        outcome["eas"] = {item["engine"]: item["eas"] for item in json.loads(both.read_text())["results"]}
    # Every network and engine takes 200 MB; the replaced ones are in runs/backups.
    shutil.rmtree((baseline if promoted else embedded_engine(candidate, CACHE)).parent)
    return {"result": "terfi" if promoted else "elendi", **outcome}


def _export(folder: Path) -> None:
    """The main network and its engine, for machines whose other files are lost."""
    for source, name in ((NETWORK, NETWORK.name), (embedded_engine(NETWORK, CACHE), BINARY.name)):
        with atomic_path(folder / name) as temporary:
            shutil.copy2(source, temporary)


def evolve(args: Namespace) -> None:
    require_file(args.teacher, "Öğretmen motoru")
    _require_memory(args.concurrency)
    args.export.mkdir(parents=True, exist_ok=True)
    args.run_dir.mkdir(parents=True, exist_ok=True)
    signal.signal(signal.SIGTERM, signal.default_int_handler)
    step = Step(args.export / "steps.log", args.hours)
    promoted = rounds = failed = 0
    with advisory_lock(args.run_dir / ".lock"):
        for rest in args.run_dir.glob("round-*"):  # of a loop that was killed
            shutil.rmtree(rest)
        _export(args.export)
        try:
            while True:
                seed = time.time_ns() // 1000
                folder = args.run_dir / f"round-{seed}"
                folder.mkdir()
                started = time.monotonic()
                try:
                    outcome = _round(args, step, folder, seed)
                    failed = 0
                except RuntimeError as error:
                    failed += 1
                    for log in folder.glob("*.log"):  # of the matches
                        shutil.copy2(log, args.export / f"failed-{seed}-{log.name}")
                    if failed == FAILED_ROUNDS:
                        raise
                    outcome = {"result": "hata", "error": str(error)}
                finally:
                    shutil.rmtree(folder)
                rounds += 1
                if outcome["result"] == "terfi":
                    promoted += 1
                    _export(args.export)
                outcome = {"time": f"{datetime.now():%Y-%m-%d %H:%M:%S}", "seed": seed,
                           "minutes": round((time.monotonic() - started) / 60, 1), **outcome}
                with (args.export / "journal.jsonl").open("a") as journal:
                    journal.write(json.dumps(outcome, ensure_ascii=False) + "\n")
                print(f"Tur {rounds}: {json.dumps(outcome, ensure_ascii=False)}", flush=True)
        except (subprocess.TimeoutExpired, KeyboardInterrupt):
            pass
    print(f"{args.export}: {rounds} tur, {promoted} terfi")
