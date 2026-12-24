"""Teacher engines: scores for datasets, and the check that a played move lost points."""

from __future__ import annotations

from concurrent.futures import ThreadPoolExecutor
import math
from pathlib import Path
import re
import subprocess
from typing import Any, Callable, Iterator, NamedTuple, Sequence

import chess
import chess.engine

MATE_CP = 2000  # centipawns of a forced mate in datasets
WIN_CP = 20000  # and in the results of search()
SCORE = re.compile(r" score (cp|mate) (-?\d+)")
WDL = re.compile(r" wdl (\d+) (\d+) (\d+)")
NO_MOVE = ("(none)", "0000")


class Label(NamedTuple):
    """A teacher's opinion of a position, for the side to move."""

    cp: int
    expected: float | None  # expected score, if the teacher reports it


def _ask(engine: Path, go: str, fens: Sequence[str]) -> list[Label]:
    """Labels of one engine process, which keeps its hash table from position to position."""
    with subprocess.Popen([engine], stdin=subprocess.PIPE, stdout=subprocess.PIPE, text=True) as process:
        def answer(command: str, end: str) -> tuple[str, str]:
            """The last line with a score, and the line that starts with `end`."""
            process.stdin.write(command + "\n")
            process.stdin.flush()
            score = ""
            for line in process.stdout:
                if line.startswith(end):
                    return score, line
                if " score " in line:
                    score = line
            raise RuntimeError(f"Öğretmen motoru kapandı: {engine}")

        answer("uci", "uciok")
        answer("setoption name Threads value 1\nsetoption name Hash value 16\n"
               "setoption name UCI_ShowWDL value true\nisready", "readyok")
        labels = []
        for fen in fens:
            info, best = answer(f"position fen {fen}\n{go}", "bestmove")
            if best.split()[1] in NO_MOVE:
                labels.append(Label(-MATE_CP, 0.0) if chess.Board(fen).is_check() else Label(0, 0.5))
                continue
            score, wdl = SCORE.search(info), WDL.search(info)
            if not score:
                raise RuntimeError(f"Öğretmen skor bildirmedi: {fen}")
            value = int(score[2])
            cp = value if score[1] == "cp" else MATE_CP if value > 0 else -MATE_CP
            wins, draws, losses = map(int, wdl.groups()) if wdl else (0, 0, 0)
            labels.append(Label(cp, (wins + draws / 2) / (wins + draws + losses) if wdl else None))
        process.stdin.write("quit\n")
    if process.returncode:
        raise RuntimeError(f"Öğretmen motoru hata verdi ({process.returncode}): {engine}")
    return labels


def search_limit(depth: int | None, nodes: int | None) -> str:
    """The go command of a limit; both limits may be given."""
    limits = [f"{name} {value}" for name, value in (("depth", depth), ("nodes", nodes)) if value]
    if not limits:
        raise ValueError("Arama sınırı gerekli: --depth ve/veya --nodes verin.")
    return "go " + " ".join(limits)


def label_positions(engine: Path, go: str, fens: Sequence[str], processes: int) -> Iterator[list[Label]]:
    """Labels in the order of the positions, in chunks; every chunk gets a fresh engine."""
    size = max(500, math.ceil(len(fens) / (4 * processes)))
    with ThreadPoolExecutor(processes) as pool:
        yield from pool.map(lambda start: _ask(engine, go, fens[start:start + size]), range(0, len(fens), size))


def open_engine(path: Path, options: dict[str, str]) -> chess.engine.SimpleEngine:
    engine = chess.engine.SimpleEngine.popen_uci(str(path), timeout=30, setpgrp=True)
    engine.configure({"Threads": "1", "Hash": "32", **options})
    return engine


def open_teacher(path: Path) -> chess.engine.SimpleEngine:
    return open_engine(path, {"UCI_ShowWDL": "true"})


def search(engine: chess.engine.SimpleEngine, board: chess.Board, nodes: int, *, game: object = None,
           root_moves: list[chess.Move] | None = None, running: list[Any] | None = None) -> dict[str, Any]:
    """The chosen move with the scores of its last complete line, all for White.

    Without a game the search starts from an empty hash table. The scores are None if the
    engine changed its mind after its last complete line. Another thread can stop the search
    through `running`, a list that holds it while it lasts.
    """
    result = {"move": None, "cp_white": None, "mate_white": None, "white_wdl": None, "depth": 0, "nodes": 0,
              "nps": 0, "seconds": 0, "pv_san": ""}
    if outcome := board.outcome(claim_draw=True):
        expected = 0.5 if outcome.winner is None else float(outcome.winner)
        return {**result, "white_wdl": expected, "cp_white": round((2 * expected - 1) * WIN_CP)}
    lines: list[chess.engine.InfoDict] = []
    running = [] if running is None else running
    with engine.analysis(board, chess.engine.Limit(nodes=nodes), game=game or object(), root_moves=root_moves) as analysis:
        running.append(analysis)
        try:
            for info in analysis:
                result.update({name: info[key] for name, key in (("nodes", "nodes"), ("nps", "nps"), ("seconds", "time"))
                               if key in info})
                if "score" in info and info.get("pv") and not info.get("lowerbound") and not info.get("upperbound"):
                    lines.append(info)
            move = analysis.wait().move
        finally:
            running.remove(analysis)
    result["move"] = move.uci()
    exact = next((line for line in reversed(lines) if line["pv"][0] == move), None)
    if exact:
        score, wdl = exact["score"].white(), exact.get("wdl")
        result.update(cp_white=score.score(mate_score=WIN_CP), mate_white=score.mate(), depth=exact["depth"],
                      white_wdl=wdl.white().expectation() if wdl else None, pv_san=board.variation_san(exact["pv"][:12]))
    return result


def check_move(find: Callable[[chess.Board, int], dict[str, Any]], board: chess.Board, played: chess.Move, *,
               screen_nodes: int, confirm_nodes: int, min_loss: float) -> dict[str, Any]:
    """Whether the played move lost at least min_loss of the expected score.

    A short screening must find the loss first and a longer search confirm it. Both compare the
    positions after the two moves with equal budgets, so their scores share one calibration.
    `find` is search() on the teacher.
    """
    def after(move: str) -> chess.Board:
        child = board.copy()
        child.push_uci(move)
        return child

    result: dict[str, Any] = {"status": "agreed", "loss": 0.0}
    for stage, nodes, root_nodes in (("screened", screen_nodes, screen_nodes),
                                     ("refuted", confirm_nodes, max(screen_nodes, confirm_nodes // 4))):
        root = find(board, root_nodes)
        if root["move"] is None:
            return {**result, "status": "finished"}
        if root["move"] == played.uci():
            return {"best": root, **result, "status": "refuted" if stage == "refuted" else "agreed"}
        children = {}
        for name, move in (("best", root["move"]), ("played", played.uci())):
            child = after(move)
            children[name] = {**find(child, nodes), "move": move, "fen": child.fen(), "check": child.is_check()}
        result.update(children, nodes=nodes)
        scores = [children[name]["white_wdl"] for name in ("best", "played")]
        if None in scores:
            return {**result, "status": "incomplete"}
        result["loss"] = (scores[0] - scores[1]) * (1 if board.turn else -1)
        if result["loss"] < min_loss:
            return {**result, "status": stage}
    return {**result, "status": "confirmed"}
