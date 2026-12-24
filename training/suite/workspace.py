"""The panel's folder with its networks and engines, and the job that is running."""

from __future__ import annotations

from collections import deque
from functools import lru_cache
from pathlib import Path
import re
import shutil
import signal
import subprocess
import threading
from typing import Any, Callable, Sequence

import chess
import chess.engine

import engines
from files import atomic_path, file_identity, file_sha256, require_file
from store import Row, Store
import teacher


CANDIDATES = ("cycle", "train", "edit")  # kinds of runs that make networks
# Names of the copies: networks by their SHA256, engines by those of sources and network, and builds that were cut off.
COPIES = re.compile(r"[0-9a-f]{64}\.nnue|[0-9a-f]{16}-[0-9a-f]{16}|build-\w{8}")


@lru_cache(maxsize=8)
def _known_sha256(path: str, size: int, mtime_ns: int) -> str:
    return file_sha256(Path(path))


def network_sha256(path: Path) -> str:
    """The SHA256 of a file, computed again only when the file has changed."""
    return _known_sha256(**file_identity(path))


class Workspace:
    """What all jobs share: the database, copies of networks, and engines built with them."""

    def __init__(self, data: Path, teacher: Path) -> None:
        self.data, self.teacher = data, require_file(teacher, "Öğretmen motor")
        self.store = Store(data / "suite.sqlite3")

    def folder(self, run_id: str) -> Path:
        return self.data / "runs" / run_id

    def network(self, run_id: str | None) -> Path:
        """The candidate that a run has made, or the engine's own network."""
        if run_id is None:
            return engines.NETWORK
        run, path = self.store.one("runs", run_id), self.folder(run_id) / "candidate.nnue"
        if run["kind"] not in CANDIDATES or "candidate_sha256" not in run["summary"]:
            raise ValueError("Bu koşu bir aday ağ üretmedi.")
        if network_sha256(path) != run["summary"]["candidate_sha256"]:
            raise ValueError(f"Aday ağ kayıttan sonra değişmiş: {path}")
        return path

    def model(self, sha256: str) -> Path:
        """The copy that snapshot() made of a network with this SHA256."""
        path = self.data / "models" / f"{sha256}.nnue"
        if network_sha256(path) != sha256:
            raise ValueError(f"Kayıtlı ağ kopyası değişmiş: {path}")
        return path

    def snapshot(self, network: Path) -> str:
        """Keeps a copy of a network, which later changes of the file do not reach; its SHA256."""
        sha256 = network_sha256(network)
        target = self.data / "models" / f"{sha256}.nnue"
        if not target.is_file():
            with atomic_path(target) as copy:
                shutil.copyfile(network, copy)
        self.model(sha256)
        return sha256

    def prune(self) -> None:
        """Removes copies of networks and engines that no run refers to any more."""
        used = {network_sha256(engines.NETWORK)}
        for run in self.store.runs():
            used.update(value for name, value in run["summary"].items() if name.endswith("_sha256"))
        engine = engines.source_fingerprint()
        names = {f"{sha256}.nnue" for sha256 in used} | {f"{engine}-{sha256[:16]}" for sha256 in used}
        for path in (*(self.data / "models").glob("*"), *(self.data / "builds").glob("*")):
            if COPIES.fullmatch(path.name) and path.name not in names:
                shutil.rmtree(path) if path.is_dir() else path.unlink()


class Cancelled(Exception):
    """The user has stopped the job."""


class Job:
    """A running run: its record, its folder, and the searches and program that a stop request ends."""

    def __init__(self, work: Workspace, run: Row) -> None:
        self.work, self.store = work, work.store
        self.id, self.kind, self.parent, self.source = run["id"], run["kind"], run["parent"], run["source"]
        self.config, self.folder = run["config"], work.folder(run["id"])
        self.stopped = threading.Event()
        self.searches: list[Any] = []
        self.process: subprocess.Popen[str] | None = None

    def cancel(self) -> None:
        """Asks the job, which runs in another thread, to end."""
        self.stopped.set()
        for search in list(self.searches):
            search.stop()
        if process := self.process:
            process.send_signal(signal.SIGINT)

    def checkpoint(self) -> None:
        if self.stopped.is_set():
            raise Cancelled

    def note(self, message: str | None, **facts: Any) -> None:
        """Tells the user what the job is doing, and adds facts to the summary of its run."""
        self.checkpoint()
        self.store.summary(self.id, message=message, **facts)

    def engine(self, network: Path, cache: Path | None = None) -> Path:
        """An engine with this network inside, kept with those of other runs or in the given folder."""
        self.note("Motor derleniyor.")
        binary = engines.embedded_engine(network, cache or self.work.data / "builds")
        self.checkpoint()
        return binary

    def search(self, engine: chess.engine.SimpleEngine, board: chess.Board, nodes: int, **options: Any) -> Row:
        """teacher.search() that a stop request ends."""
        self.checkpoint()
        result = teacher.search(engine, board, nodes, running=self.searches, **options)
        self.checkpoint()
        return result

    def command(self, command: Sequence[Any], name: str, read: Callable[[str], bool]) -> None:
        """Runs a program and gives `read` the lines of its output; those it returns True for go to a log."""
        self.checkpoint()
        last: deque[str] = deque(maxlen=12)
        with ((self.folder / f"{name}.log").open("w") as log,
              subprocess.Popen([str(part) for part in command], stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
                               start_new_session=True) as process):
            self.process = process
            try:
                self.checkpoint()
                for line in process.stdout:
                    if read(line):
                        log.write(line)
                        last.append(line)
            except BaseException:
                process.send_signal(signal.SIGINT)
                raise
            finally:
                self.process = None
        self.checkpoint()
        if process.returncode:
            raise RuntimeError(f"{name} başarısız ({process.returncode}):\n{''.join(last)}")
