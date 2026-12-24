"""The runs of the panel: their settings, the one job that runs at a time, and what the pages show."""

from __future__ import annotations

from datetime import datetime, timezone
import json
from pathlib import Path
import re
import secrets
import shutil
import threading
import traceback
from typing import Any, Callable, NamedTuple

import behavior
import engines
import jobs
import network
import stages
from store import Row
from workspace import Job, Workspace, network_sha256


# Fields of requests

class Setting(NamedTuple):
    default: Any  # refused by `accepts` if the field has to be sent
    accepts: Callable[[Any], bool]
    rule: str


def _whole(default: int | None, values: range = range(1, 2**53)) -> Setting:
    return Setting(default, lambda value: type(value) is int and value in values,
                   f"{values[0]} ile {values[-1]} arasında bir {'çift ' if values.step == 2 else ''}tamsayı")


def _part(default: float) -> Setting:
    return Setting(default, lambda value: type(value) in (int, float) and 0 < value < 1, "0 ile 1 arasında bir sayı")


def _flag(default: bool) -> Setting:
    return Setting(default, lambda value: type(value) is bool, "true veya false")


def _text(default: str, pattern: str, rule: str) -> Setting:
    return Setting(default, lambda value: type(value) is str and re.fullmatch(pattern, value, re.DOTALL) is not None, rule)


def _list(kind: type, rule: str) -> Setting:
    return Setting([], lambda value: type(value) is list and all(type(item) is kind for item in value), rule)


def _optional(setting: Setting) -> Setting:
    return Setting(None, lambda value: value is None or setting.accepts(value), setting.rule)


RUN = _text("", r".+", "bir koşunun kimliği")
FEN = _text("", r".+", "bir konum (FEN)")
SHA256 = _text("", r"[0-9a-f]{64}", "ağın SHA256 değeri")
MODEL = {"model_run_id": _optional(RUN)}
DRAFT = {**MODEL, "base_sha256": SHA256, "operations": _list(dict, "bir düzenleme listesi")}
ANALYSIS = {"nodes": _whole(2000), "diagnostic_nodes": _whole(16000), "screen_nodes": _whole(2000),
            "confirm_nodes": _whole(20000), "min_loss": _part(0.1)}
MATCH = {"match_games": _whole(600, range(2, 100001, 2)), "match_mode": _text("time", "time|nodes", "time veya nodes"),
         "tc": _text("2+0.02", r"\d+(\.\d+)?\+\d+(\.\d+)?", "2+0.02 biçiminde bir süre"), "match_nodes": _whole(4000),
         "concurrency": _whole(2), "sprt": _flag(False), "seed": _whole(20261104, range(2**31))}
TRAINING = {"epochs": _whole(4), "batch_size": _whole(128), "lr": _part(5e-5), "head_lr": _part(1e-4),
            "replay_ratio": _whole(2), "auto_compare": _flag(True), **MATCH}
STAGES = {**DRAFT, "base_sha256": _optional(SHA256), "moves": _list(int, "bir hata listesi"), "fen": _optional(FEN),
          "game_id": _optional(_whole(None)), "ply": _whole(0, range(2**53)), "nodes": _whole(4000),
          "diagnostic_nodes": _whole(32000), "q_nodes": _whole(32000), "confirm_nodes": _whole(128000),
          "confirmation_nodes": _whole(1024000), "min_loss": _part(0.1)}
LARGER = (("nodes", "diagnostic_nodes"), ("screen_nodes", "confirm_nodes"), ("confirm_nodes", "confirmation_nodes"))


class Kind(NamedTuple):
    run: Callable[[Job], None]
    parent: bool | None  # whether it continues another run; None if it can do both
    settings: dict[str, Setting]


KINDS = {
    "cycle": Kind(jobs.cycle, False, {**MODEL, "games": _whole(16), "max_plies": _whole(160), **ANALYSIS,
                                      "auto_train": _flag(True), **TRAINING}),
    "import": Kind(jobs.import_games, False, {**MODEL, **ANALYSIS}),
    "train": Kind(jobs.train, True, TRAINING),
    "compare": Kind(jobs.compare, True, MATCH),
    "promote": Kind(jobs.promote, True, {}),
    "edit": Kind(network.edit, False, DRAFT),
    "measure": Kind(behavior.measure, False, {**DRAFT, "positions": _whole(512)}),
    "probe": Kind(behavior.probe, False, {**DRAFT, "channel": _whole(None, network.VALUES["channel"]), "fen": FEN,
                                          "nodes": _whole(4000)}),
    "stages": Kind(stages.stages, None, STAGES),
}
START = {"kind": _text("", "|".join(KINDS), "bir işlem türü"), "parent": _optional(RUN),
         "config": Setting({}, lambda value: type(value) is dict, "bir ayar nesnesi"), "pgn": _text("", ".*", "bir PGN metni")}
DELETION = {"runs": _list(str, "bir koşu listesi")}
SELECTION = {"selected": Setting(None, lambda value: type(value) is bool, "true veya false")}
INSPECTION = {**DRAFT, "base_sha256": _optional(SHA256), "fen": _optional(FEN),
              **{name: _whole(0, network.VALUES[name]) for name in ("channel", "king_bucket", "piece")}}


def checked(settings: dict[str, Setting], given: Row) -> Row:
    """All fields of a request; an error for one that is unknown, missing or unusable."""
    if unknown := given.keys() - settings.keys():
        raise ValueError(f"Bilinmeyen alan: {', '.join(sorted(unknown))}")
    values = {name: given.get(name, setting.default) for name, setting in settings.items()}
    for name, value in values.items():
        if not settings[name].accepts(value):
            raise ValueError(f"{name}: {settings[name].rule} gerekli.")
    for small, large in LARGER:
        if {small, large} <= values.keys() and values[large] <= values[small]:
            raise ValueError(f"{large}, {small} değerinden büyük olmalı.")
    return values


# Application

class Application:
    def __init__(self, data: Path, teacher: Path) -> None:
        self.work = Workspace(data, teacher)
        self.store = self.work.store
        self.lock = threading.Lock()  # guards what follows, and everything that must not happen during a job
        self.job: Job | None = None
        self.worker: threading.Thread | None = None

    def start(self, request: Row) -> str:
        """Starts a job; the id of its run."""
        name, parent, config, pgn = checked(START, request).values()
        kind = KINDS[name]
        config = checked(kind.settings, config)
        if kind.parent not in (None, parent is not None):
            raise ValueError(f"{name}: kaynak koşu {'gerekli' if kind.parent else 'verilemez'}.")
        if name == "import":
            jobs.read_pgn(pgn)
        origin = config["model_run_id"] if name == "edit" else parent
        source = self.store.one("runs", origin)["source"] if origin else None
        if parent and "baseline_sha256" not in self.store.one("runs", source)["summary"]:
            raise ValueError("Kaynak koşunun ne oyunu ne de aday ağı var.")
        with self.lock:
            self._require_idle()
            run_id = f"{datetime.now():%Y%m%d-%H%M%S}-{secrets.token_hex(3)}"
            folder = self.work.folder(run_id)
            folder.mkdir(parents=True)
            if name == "import":
                (folder / "import.pgn").write_text(pgn)
            self.store.write("INSERT INTO runs(id, kind, parent, source, state, created, config) "
                             "VALUES(?, ?, ?, ?, 'running', ?, ?)", run_id, name, parent, source or run_id,
                             datetime.now(timezone.utc).isoformat(), json.dumps(config))
            self.job = Job(self.work, self.store.one("runs", run_id))
            self.worker = threading.Thread(target=self._run, args=(self.job, kind.run))
            self.worker.start()
        return run_id

    def _require_idle(self) -> None:
        if self.job:
            raise RuntimeError("Bir işlem çalışıyor. Bitmesini bekleyin veya durdurun.")

    def _run(self, job: Job, function: Callable[[Job], None]) -> None:
        state, error = "completed", None
        try:
            function(job)
        except Exception as reason:
            if job.stopped.is_set():  # which can end a job with any exception
                state, error = "cancelled", "Tamamlanan kayıtlar duruyor."
            else:
                state, error = "failed", str(reason) or type(reason).__name__
                (job.folder / "error.log").write_text(traceback.format_exc())
        with self.lock:
            self.store.write("UPDATE runs SET state = ?, error = ? WHERE id = ?", state, error, job.id)
            self.job = None

    def stop(self) -> None:
        with self.lock:
            if self.job:
                self.store.write("UPDATE runs SET state = 'stopping' WHERE id = ?", self.job.id)
                self.job.cancel()

    def close(self) -> None:
        """Ends the running job, if there is one, and waits for it."""
        self.stop()
        if self.worker:
            self.worker.join()

    def delete(self, request: Row) -> None:
        """Deletes runs with everything that continues them, and the files that only they used."""
        chosen = checked(DELETION, request)["runs"]
        with self.lock:
            self._require_idle()
            before = {run["id"] for run in self.store.runs()}
            with self.store.connection() as db:
                db.executemany("DELETE FROM runs WHERE id = ?", [(run_id,) for run_id in chosen])
                db.execute("UPDATE runs SET source = id WHERE source NOT IN (SELECT id FROM runs)")
            for run_id in before - {run["id"] for run in self.store.runs()}:
                shutil.rmtree(self.work.folder(run_id))
            self.work.prune()

    def select(self, move_id: int, request: Row) -> None:
        """Whether training uses a mistake."""
        selected = checked(SELECTION, request)["selected"]
        with self.lock:
            self._require_idle()
            self.store.one("moves", move_id)
            self.store.write("UPDATE moves SET selected = ? WHERE id = ?", selected, move_id)

    # Views

    def state(self) -> Row:
        job = self.job
        return {"runs": self.store.runs(), "active": job.id if job else None, "network_sha256": network_sha256(engines.NETWORK)}

    def detail(self, run_id: str) -> Row:
        """A run with its games, the mistakes it learns from, and the newest test of its candidate."""
        run = self.store.one("runs", run_id)
        source = self.store.one("runs", run["source"])
        tests = [test for test in self.store.runs()
                 if test["kind"] == "compare" and test["parent"] == run_id and "match" in test["summary"]]
        return {**run, "games": self.store.games(source["id"], "selfplay"), "match_games": self.store.games(run_id, "match"),
                "errors": self.store.mistakes(source), "latest_compare": tests[0] if tests else None}

    def inspect(self, request: Row) -> Row:
        """Everything the editor shows about a network."""
        selection = checked(INSPECTION, request)
        view = network.inspect(self.work, selection)
        return {**view, "behavior": behavior.measured(self.work, selection, view["sha256"])}
