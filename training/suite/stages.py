"""Where a mistake comes from: the network's evaluation, the quiescence search or the deeper search."""

from __future__ import annotations

import json
from pathlib import Path
import tempfile
from typing import Any

import chess
import chess.engine

from engines import MEASURED, source_fingerprint
from files import atomic_json, file_sha256
from network import Draft, engine_with, require_board, selected
from store import Row, Store
import teacher
from workspace import Job

LABELS = {
    "agreement": "Aynı hamle seçildi",
    "incomplete": "Eksik arama sonucu",
    "teacher_refuted": "Öğretmen farkı doğrulanmadı",
    "terminal": "Sonuçlanmış devam · NNUE hedefi değil",
    "mirror_sensitive": "QS renk aynasına duyarlı",
    "deep_reverses_qs": "Sıralama derin aramada tersine dönüyor",
    "deep_corrects_qs": "Derin arama QS farkını düzeltiyor",
    "qs_reverses_static": "Sıralama QS'de tersine dönüyor",
    "qs_corrects_static": "QS statik sıralamayı düzeltiyor",
    "nnue_probe_candidate": "NNUE müdahalesi için aday",
    "root_context": "Çocuk aramaları alternatifi destekliyor",
    "unresolved": "Kök neden ayrıştırılmadı",
}


# The engine's own trace

def _trace(job: Job, engine: chess.engine.SimpleEngine, board: chess.Board, nodes: int) -> Row:
    """The leaf from which a fresh quiescence search takes its score."""
    class Trace(chess.engine.BaseCommand[dict[str, Any]]):
        def start(self) -> None:
            self._engine.send_line("ucinewgame")
            self._engine._position(board)
            self._engine.send_line(f"evaltrace nodes {nodes}")

        def line_received(self, line: str) -> None:
            if line.startswith("info string evaltrace "):
                self.result.set_result(json.loads(line.removeprefix("info string evaltrace ")))
                self.set_finished()

    class Search:
        """What a stop request ends."""

        def stop(self) -> None:
            engine.protocol.loop.call_soon_threadsafe(engine.protocol.send_line, "stop")

    job.checkpoint()
    job.searches.append(search := Search())
    try:
        trace = engine.communicate(Trace)
    finally:
        job.searches.remove(search)
    job.checkpoint()
    if not trace.get("trace_verified"):
        raise RuntimeError(f"Motorun QS izi, izsiz aramasıyla eşleşmedi: {trace}")
    line = [chess.Move.from_uci(move) for move in trace["pv"]]
    leaf_board, leaf = board.copy(), trace["leaf"]
    for move in line:
        leaf_board.push(move)
    # The score is the network's own opinion of a quiet leaf.
    trace["quiet_leaf"] = (trace["complete"] and leaf["uses_nnue"] and not leaf["non_losing_captures"]
                           and not leaf["checking_captures"] and not leaf_board.is_check()
                           and not leaf_board.is_game_over(claim_draw=True)
                           and trace["q_raw"] == (-1) ** len(line) * leaf["corrected_raw"])
    trace["pv_san"] = board.variation_san(line)
    return trace


def _mirrored(board: chess.Board) -> chess.Board:
    """The same game with colours swapped."""
    mirrored = board.root().mirror()
    for move in board.move_stack:
        mirrored.push(chess.Move(chess.square_mirror(move.from_square), chess.square_mirror(move.to_square), move.promotion))
    return mirrored


# Comparison of two moves

def _value(search: Row, white: bool) -> int | None:
    """A search's score for one side, with shorter mates further out."""
    if search["cp_white"] is None:
        return None
    return (search["cp_white"] - (search["mate_white"] or 0)) * (1 if white else -1)


def _preference(best: int | None, played: int | None, tolerance: int) -> str | None:
    if best is None or played is None:
        return None
    return "best" if best > played + tolerance else "played" if played > best + tolerance else "tie"


def _classify(case: Row, preferences: Row, loss: float | None, min_loss: float) -> str:
    """The first stage that explains why the engine prefers the played move; a hypothesis, not a proof."""
    branches = case["branches"].values()
    if case["played"] == case["alternative"]:
        return "agreement"
    if loss is None:
        return "incomplete"
    if loss < min_loss:
        return "teacher_refuted"
    if any(branch["deep"]["move"] is None for branch in branches):
        return "terminal"
    if any(not branch["trace"]["complete"] or branch["deep"]["cp_white"] is None for branch in branches):
        return "incomplete"
    if not all(branch["mirror_agrees"] for branch in branches):
        return "mirror_sensitive"
    corrected, quiet, deep = (preferences[stage] for stage in ("corrected", "q", "deep"))
    if (quiet, deep) == ("best", "played"):
        return "deep_reverses_qs"
    if (quiet, deep) == ("played", "best"):
        return "deep_corrects_qs"
    if (corrected, quiet) == ("best", "played"):
        return "qs_reverses_static"
    if (corrected, quiet) == ("played", "best"):
        return "qs_corrects_static"
    if quiet == deep == "played" and all(branch["trace"]["quiet_leaf"] for branch in branches):
        return "nnue_probe_candidate"
    if quiet == deep == "best":
        return "root_context"
    return "unresolved"


def _loss(scores: Row, white: bool) -> float | None:
    """What the played move costs according to the teacher."""
    values = [scores[name]["white_wdl"] for name in ("best", "played")]
    return None if None in values else (values[0] - values[1]) * (1 if white else -1)


def _case(job: Job, engine: chess.engine.SimpleEngine, judge: chess.engine.SimpleEngine, board: chess.Board,
          played: str | None, alternative: str | None, min_loss: float) -> Row:
    """Both moves at every stage: static evaluation, quiescence search, short and deep search, teacher."""
    config, white = job.config, board.turn
    low, deep = (job.search(engine, board, config[name]) for name in ("nodes", "diagnostic_nodes"))
    played = played or low["move"]
    alternative = alternative or job.search(judge, board, config["confirm_nodes"])["move"]
    case: Row = {"fen": board.fen(), "history": len(board.move_stack), "low": low["move"], "deep": deep["move"],
                 "played": played, "alternative": alternative, "branches": {}}
    children: dict[str, chess.Board] = {}
    values: dict[str, Row] = {}
    for name, move in (("best", alternative), ("played", played)):
        child = children[name] = board.copy()
        child.push_uci(move)
        trace, mirror = (_trace(job, engine, position, config["q_nodes"]) for position in (child, _mirrored(child)))
        searches = {stage: job.search(engine, child, config[limit])
                    for stage, limit in (("low", "nodes"), ("deep", "diagnostic_nodes"))}
        case["branches"][name] = {
            "san": board.san(chess.Move.from_uci(move)), "trace": trace, **searches,
            "mirror_agrees": (trace["complete"] and mirror["complete"] and trace["static_raw"] == mirror["static_raw"]
                              and abs(trace["q_raw"] - mirror["q_raw"]) <= 2),
            "teacher": {**job.search(judge, child, config["confirm_nodes"]), "move": move, "fen": child.fen(),
                        "check": child.is_check()}}
        # The trace speaks for the opponent, who is to move after ours.
        values[name] = {"corrected": None if trace["corrected_raw"] is None else -trace["corrected_raw"],
                        "q": -trace["q_raw"] if trace["complete"] else None, "deep": _value(searches["deep"], white)}
    preferences = {stage: _preference(values["best"][stage], values["played"][stage], 2 if stage == "q" else 1)
                   for stage in ("corrected", "q", "deep")}
    verdict = {name: branch["teacher"] for name, branch in case["branches"].items()}
    case["verdict"] = {"nodes": config["confirm_nodes"], "loss": _loss(verdict, white), **verdict}
    observation = _classify(case, preferences, case["verdict"]["loss"], min_loss)
    if observation in ("qs_reverses_static", "nnue_probe_candidate") and all(
            branch["trace"]["quiet_leaf"] for branch in case["branches"].values()):
        # Worth an experiment with the network, so the teacher has to be sure.
        verdict = {name: {**item, **job.search(judge, children[name], config["confirmation_nodes"]), "move": item["move"]}
                   for name, item in verdict.items()}
        case["verdict"] = {"nodes": config["confirmation_nodes"], "loss": _loss(verdict, white), **verdict}
        observation = _classify(case, preferences, case["verdict"]["loss"], min_loss)
        case["candidate"] = observation in ("qs_reverses_static", "nnue_probe_candidate")
    return {**case, "observation": LABELS[observation]}


# Jobs

def _with_history(store: Store, game_id: int, ply: int) -> chess.Board:
    """The position after a number of moves of a recorded game, which knows its earlier positions."""
    game = store.game(game_id)
    if not 0 <= ply <= len(game["moves"]):
        raise ValueError(f"Oyunda {ply} yarım hamle yok.")
    board = chess.Board(game["initial_fen"])
    for move in game["moves"][:ply]:
        board.push_uci(move["uci"])
    return board


def stages(job: Job) -> None:
    """Follows mistakes of the parent run, or one position of the editor, through the stages of the engine."""
    config, store = job.config, job.store
    if job.parent:
        source = store.one("runs", job.source)
        draft = Draft(job.work.model(source["summary"]["baseline_sha256"]), [])
        mistakes = [move for move in store.mistakes(source) if not config["moves"] or move["id"] in config["moves"]]
        positions = [(_with_history(store, move["game_id"], move["ply"] - 1), move["uci"], move["verdict"]["best"]["move"])
                     for move in mistakes]
        min_loss = source["config"]["min_loss"]
    else:
        draft, mistakes = selected(job.work, config)[0], []
        board = _with_history(store, config["game_id"], config["ply"]) if config["game_id"] else require_board(config["fen"])
        positions, min_loss = [(board, None, None)], config["min_loss"]
    if not positions or any(board.is_game_over(claim_draw=True) for board, *_ in positions):
        raise ValueError("Aşama analizi için sonuçlanmamış en az bir konum gerekli.")
    teacher_sha256 = file_sha256(job.work.teacher)
    cases: list[Row] = []
    with tempfile.TemporaryDirectory(prefix="stages-", dir=job.folder) as folder:
        binary, sha256 = engine_with(job, draft, Path(folder))
        store.summary(job.id, network_sha256=sha256, engine_source=source_fingerprint(), stage_total=len(positions))
        with teacher.open_engine(binary, MEASURED) as engine, teacher.open_teacher(job.work.teacher) as judge:
            for number, position in enumerate(positions, 1):
                job.note(f"Konum {number} / {len(positions)}", stage_completed=len(cases))
                cases.append(_case(job, engine, judge, *position, min_loss))
                if job.parent:
                    cases[-1].update(game=mistakes[number - 1]["game_number"], ply=mistakes[number - 1]["ply"])
                atomic_json(job.folder / "stages.json", cases)
    job.note(None, stage_completed=len(cases))
    if job.parent and teacher_sha256 == source["summary"]["teacher_sha256"]:
        for move, case in zip(mistakes, cases):
            if case["verdict"]["loss"] is not None and case["verdict"]["nodes"] > move["verdict"]["nodes"]:
                store.write("UPDATE moves SET analysis = json_set(analysis, '$.review', json(?)) WHERE id = ?",
                            json.dumps(case["verdict"]), move["id"])
