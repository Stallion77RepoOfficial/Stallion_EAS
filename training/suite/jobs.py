"""Learning games with the teacher's checks, training on what they show, power tests and promotion."""

from __future__ import annotations

from collections import defaultdict
from functools import partial
import io
import json
import math
from pathlib import Path
import re
import sys
from typing import Any, Iterator

import chess
import chess.engine
import chess.pgn
import numpy as np

import engines
from files import file_sha256
import matches
import pgn_reports
from match_live import MatchReader
import sbin_tool
from sbin_tool import OPENINGS, ROOT as TRAINING
from store import Row
import teacher
from workspace import Job


class TooFewMistakes(ValueError):
    """The games do not hold enough proven mistakes to train on."""


# Learning games

def cycle(job: Job) -> None:
    """Self-play, and with it, if chosen, the training of a candidate and its power test."""
    openings = np.random.default_rng(job.config["seed"]).permutation(sbin_tool.load_openings(OPENINGS)).tolist()
    games = []
    for number in range(job.config["games"]):
        game = chess.pgn.Game({"Event": "Stallion Training Suite", "White": "Stallion", "Black": "Stallion", "Result": "*"})
        game.setup(openings[number % len(openings)])
        games.append(game)
    _analyse(job, games)
    if job.config["auto_train"]:
        try:
            train(job)
        except TooFewMistakes as reason:
            job.note(str(reason))


class _StrictGame(chess.pgn.GameBuilder):
    def handle_error(self, error: Exception) -> None:
        raise ValueError(f"PGN bozuk veya yasal olmayan bir hamle içeriyor: {error}")


def read_pgn(text: str) -> list[chess.pgn.Game]:
    games = list(iter(partial(chess.pgn.read_game, io.StringIO(text), Visitor=_StrictGame), None))
    if not games:
        raise ValueError("PGN içinde oyun bulunamadı.")
    return games


def import_games(job: Job) -> None:
    """The teacher's checks for recorded games."""
    _analyse(job, read_pgn((job.folder / "import.pgn").read_text()))


def _own_moves(job: Job, engine: chess.engine.SimpleEngine, board: chess.Board, game: int) -> Iterator[tuple[chess.Move, Row]]:
    """The engine's moves against itself; the caller makes them on the board."""
    for _ in range(job.config["max_plies"]):
        if board.is_game_over(claim_draw=True):
            return
        search = job.search(engine, board, job.config["nodes"], game=game)
        yield chess.Move.from_uci(search["move"]), search


def _family(game: chess.pgn.Game) -> int:
    """Games from one opening are one family; recorded games share it if their first eight moves lead to one position."""
    board = game.board()
    if board == chess.Board():
        for move in list(game.mainline_moves())[:16]:
            board.push(move)
    return sbin_tool.position_keys([board.fen()])[0]


def _score(search: Row) -> chess.engine.PovScore:
    mate, cp = search["mate_white"], search["cp_white"]
    return chess.engine.PovScore(chess.engine.Cp(cp) if mate is None else chess.engine.Mate(mate), chess.WHITE)


def _diagnosis(job: Job, engine: chess.engine.SimpleEngine, board: chess.Board, played: str, best: str) -> Row:
    """Whether the engine finds the better move by itself if it searches more nodes."""
    low, high = (job.search(engine, board, job.config[name]) for name in ("nodes", "diagnostic_nodes"))
    if high["move"] == played:
        diagnosis = "unchanged"
    elif (low["move"], high["move"]) == (played, best):
        diagnosis = "search_sensitive"
    else:
        diagnosis = "unresolved"
    return {"low": low, "high": high, "diagnosis": diagnosis}


def _analyse(job: Job, games: list[chess.pgn.Game]) -> None:
    """Plays the games, or replays recorded ones, while the teacher checks every move."""
    config, store = job.config, job.store
    baseline = job.work.snapshot(job.work.network(config["model_run_id"]))
    store.summary(job.id, baseline_sha256=baseline, teacher_sha256=file_sha256(job.work.teacher))
    binary = job.engine(job.work.model(baseline))
    job.note("Oyunlar ve öğretmen analizi çalışıyor.")
    limits = {name: config[name] for name in ("screen_nodes", "confirm_nodes", "min_loss")}
    with (teacher.open_engine(binary, engines.MEASURED) as player, teacher.open_engine(binary, engines.MEASURED) as examiner,
          teacher.open_teacher(job.work.teacher) as judge, (job.folder / "games.pgn").open("w") as pgn):
        for number, game in enumerate(games, 1):
            board, names = game.board(), [game.headers[color] for color in ("White", "Black")]
            game_id = store.write("INSERT INTO games(run_id, purpose, number, white, black, initial_fen, family) "
                                  "VALUES(?, 'selfplay', ?, ?, ?, ?, ?)", job.id, number, *names, board.fen(), str(_family(game)))
            node = record = chess.pgn.Game(game.headers)
            moves = (((move, {}) for move in game.mainline_moves()) if job.kind == "import"
                     else _own_moves(job, player, board, game_id))
            for ply, (move, search) in enumerate(moves, 1):
                after = board.copy(stack=False)
                after.push(move)
                move_id = store.write("INSERT INTO moves(game_id, ply, uci, san, fen_before, fen_after, search) "
                                      "VALUES(?, ?, ?, ?, ?, ?, ?)", game_id, ply, move.uci(), board.san(move), board.fen(),
                                      after.fen(), json.dumps(search))
                analysis = teacher.check_move(partial(job.search, judge), board, move, **limits)
                confirmed = analysis["status"] == "confirmed"
                if confirmed:
                    analysis |= _diagnosis(job, examiner, board, move.uci(), analysis["best"]["move"])
                store.write("UPDATE moves SET analysis = ? WHERE id = ?", json.dumps(analysis), move_id)
                node = node.add_variation(move, nags=[chess.pgn.NAG_MISTAKE] if confirmed else [])
                if search.get("cp_white") is not None:
                    node.set_eval(_score(search), search["depth"])
                board.push(move)
            if game.headers["Result"] == "*":
                record.headers["Result"] = board.result(claim_draw=True)
            store.write("UPDATE games SET result = ? WHERE id = ?", record.headers["Result"], game_id)
            print(record, file=pgn, end="\n\n", flush=True)
    job.note(None)


# Training

def _lessons(job: Job, source: Row, baseline: Path) -> tuple[sbin_tool.Dataset, float, dict[str, int]]:
    """A dataset with the share of its positions to hold out, and the sizes of both parts.

    It holds the teacher's verdicts about both moves of every mistake, and other positions of the same
    games with the baseline's own evaluations, which keep the rest of the network in place.
    """
    from nnue_model import label_with_network  # both load PyTorch, which nothing else in the panel needs
    from trainer import split_rows
    mistakes = [move for move in job.store.mistakes(source) if move["usable"] and move["selected"]]
    if len({move["family"] for move in mistakes}) < 2:
        raise TooFewMistakes("Eğitim için en az iki açılış ailesinden kullanılabilir, doğrulanmış hata gerekli.")
    verdicts = [(move["verdict"][child], int(move["family"])) for move in mistakes for child in ("best", "played")]
    # Recorded games share their first moves, which must not connect their families.
    others = [move for move in job.store.moves(source["id"]) if source["kind"] == "cycle" or move["ply"] > 16]
    taught = sbin_tool.pack_positions([(child["fen"], child["white_wdl"], child["cp_white"]) for child, _ in verdicts])
    replayed = sbin_tool.pack_positions([(move["fen_before"], 0.5, 0) for move in others])
    seen: set[int] = set()
    first = sbin_tool.new_rows(taught, range(len(taught)), seen, len(taught))
    order = np.random.default_rng(job.config["seed"]).permutation(np.flatnonzero(sbin_tool.screen(replayed, ["check"]) == 0))
    wanted = max(4 * job.config["batch_size"], job.config["replay_ratio"] * len(first))
    second = sbin_tool.new_rows(replayed, order, seen, len(seen) + wanted)
    kept = replayed[second]
    label_with_network(kept, baseline, "auto")
    families = [verdicts[row][1] for row in first] + [int(others[row]["family"]) for row in second]
    dataset = sbin_tool.Dataset(np.concatenate((taught[first], kept)), np.array(families, np.uint64),
                                np.repeat(np.array([1, 0], np.uint8), (len(first), len(second))))
    for share in (0.1, 0.15, 0.2, 0.25, 0.3, 0.4, 0.5):
        training, validation = split_rows(dataset, share)
        if len(training) >= job.config["batch_size"] and dataset.kinds[training].any() and len(validation):
            return dataset, share, {"train": len(training), "validation": len(validation)}
    raise TooFewMistakes("Bağımsız doğrulama konumu veya yeterli eğitim konumu yok; daha çok açılıştan oyun üretin.")


def _start(job: Job, baseline: Path, sha256: str) -> list[Any]:
    """The newest checkpoint whose network is the baseline, since it is more precise, or the baseline itself."""
    for run in job.store.runs():
        if run["kind"] in ("cycle", "train") and run["summary"].get("candidate_sha256") == sha256:
            return ["--warm-start", job.work.folder(run["id"]) / "candidate.pt"]
    return ["--resume", baseline]


def train(job: Job) -> None:
    """Trains a candidate on the mistakes of the source run, and tests it if chosen."""
    config, source = job.config, job.store.one("runs", job.source)
    sha256 = source["summary"]["baseline_sha256"]
    baseline = job.work.model(sha256)
    job.note("Veri kümesi hazırlanıyor.", baseline_sha256=sha256)
    dataset, share, split = _lessons(job, source, baseline)
    sbin_tool.write_dataset(job.folder / "train.sbin", dataset)
    candidate = job.folder / "candidate.nnue"
    taught = int(dataset.kinds.sum())
    job.note("Eğitim çalışıyor.", teacher_positions=taught, replay_positions=len(dataset.kinds) - taught, split=split)

    def read(line: str) -> bool:
        if match := re.match(r"Başlangıç kuantize doğrulama kaybı=(\S+)", line):
            job.store.summary(job.id, initial_loss=float(match[1]))
        elif match := re.match(r"  \[Epoch (\d+)/(\d+)\] (\S+)/(\S+)", line):
            numbers = (int(text.replace(",", "")) for text in match.groups())
            job.store.summary(job.id, **dict(zip(("epoch", "epoch_total", "step", "steps"), numbers)))
        elif line.startswith("Epoch "):
            job.store.summary(job.id, epochs=json.loads(candidate.with_suffix(".metrics.json").read_text()))
        return True

    options = {"dataset": job.folder / "train.sbin", "output": candidate, "epochs": config["epochs"],
               "patience": config["epochs"], "batch-size": config["batch_size"], "lr": config["lr"],
               "head-lr": config["head_lr"], "validation": share, "seed": config["seed"]}
    job.command([sys.executable, "-u", TRAINING / "stallion.py", "train", "--no-swa", "--verbose", *_start(job, baseline, sha256),
                 *(part for name, value in options.items() for part in (f"--{name}", value))], "train", read)
    changed = file_sha256(candidate) != sha256
    job.note(None if changed else "Eğitim ağı değiştirmedi.", candidate_sha256=file_sha256(candidate))
    if changed and config["auto_compare"]:
        _match(job, candidate, baseline)


# Power tests

def _unseen_openings(job: Job, candidate: str) -> list[str]:
    """Openings that occurred neither in the games the candidate learned from nor in its earlier tests."""
    fens = {game["initial_fen"] for game in job.store.games(job.source, "selfplay")}
    fens.update(move["fen_after"] for move in job.store.moves(job.source))
    fens.update(move["verdict"]["best"]["fen"] for move in job.store.mistakes(job.store.one("runs", job.source)))
    for run in job.store.runs():
        if run["summary"].get("candidate_sha256") == candidate:
            fens.update(game["initial_fen"] for game in job.store.games(run["id"], "match"))
    seen = set(sbin_tool.position_keys(list(fens)))
    openings = sbin_tool.load_openings(OPENINGS)
    records = sbin_tool.pack_positions([(fen, 0.5, 0) for fen in openings])
    order = np.random.default_rng(job.config["seed"]).permutation(len(openings))
    wanted = job.config["match_games"] // 2
    rows = sbin_tool.new_rows(records, order, seen, len(seen) + wanted)
    if len(rows) < wanted:
        raise ValueError(f"Bu aday için kullanılmamış {len(rows)} açılış kaldı; {wanted} gerekli.")
    return [openings[row] for row in rows]


def paired_elo(pairs: np.ndarray, seed: int) -> Row:
    """The Elo difference with its 95 % interval, from the mean score of each opening's two games."""
    means = np.random.default_rng(seed).multinomial(len(pairs), np.full(len(pairs), 1 / len(pairs)), 10_000) @ pairs / len(pairs)
    low, high = np.quantile(means, (0.025, 0.975))
    if low == high:  # equal pairs prove no certainty: Hoeffding's bound
        radius = math.sqrt(math.log(40) / (2 * len(pairs)))
        low, high = low - radius, high + radius
    return {"elo": matches.elo_difference(pairs.mean()), "ci95": [matches.elo_difference(low), matches.elo_difference(high)]}


def compare(job: Job) -> None:
    """The power test of the parent's candidate against the network it comes from."""
    parent = job.store.one("runs", job.parent)["summary"]
    _match(job, job.work.network(job.parent), job.work.model(parent["baseline_sha256"]))


def _match(job: Job, candidate: Path, baseline: Path) -> None:
    config = job.config
    sha256 = [file_sha256(path) for path in (candidate, baseline)]
    if sha256[0] == sha256[1]:
        raise ValueError("Aday ve taban ağ aynı; maç yapılmaz.")
    openings = _unseen_openings(job, sha256[0])
    job.store.summary(job.id, candidate_sha256=sha256[0], baseline_sha256=sha256[1])
    names = [digest[:12] for digest in sha256]
    players = [matches.Player(name, [job.engine(path)]) for name, path in zip(names, (candidate, baseline))]
    book, pgn = job.folder / "match-openings.epd", job.folder / "match.pgn"
    matches.write_openings(book, openings)
    limits = [f"tc={config['tc']}"] if config["match_mode"] == "time" else ["tc=inf", f"nodes={config['match_nodes']}"]
    gain = matches.SPRT_ELO if config["sprt"] else None
    command = matches.cutechess_command(TRAINING / "cutechess-cli", players, limits=limits, games=config["match_games"],
                                        concurrency=config["concurrency"], seed=config["seed"], pgn=pgn, book=book,
                                        order="sequential", sprt=gain)
    score, reader = matches.Score(names[0], gain), MatchReader(job, openings)

    def read(line: str) -> bool:
        if reader.read(line):
            return False
        if score.read(line):
            job.store.summary(job.id, match={name: getattr(score, name) for name in ("wins", "losses", "draws", "games")})
        return True

    job.note("Güç testi oynanıyor.")
    try:
        job.command([*command, "-debug", "all"], "match", read)
    finally:
        reader.flush()
    score.require_complete(config["match_games"])
    pairs = defaultdict(list)
    for game in job.store.games(job.id, "match"):
        if game["result"] != "*":  # an SPRT ends with games on the board
            points = {"1-0": 1, "0-1": 0, "1/2-1/2": 0.5}[game["result"]]
            pairs[(game["number"] - 1) // 2].append(points if game["white"] == names[0] else 1 - points)
    means = np.array([sum(pair) / 2 for pair in pairs.values() if len(pair) == 2])
    job.note("EAS hesaplanıyor.", match={**paired_elo(means, config["seed"]), "sprt": score.sprt})
    points = {result["engine"]: result["eas"] for result in pgn_reports.eas_report(pgn, TRAINING / "assets")["results"]}
    job.note(None, eas={"Candidate": points[names[0]], "Baseline": points[names[1]]})


# Promotion

def promote(job: Job) -> None:
    """Makes the parent's candidate the engine's own network, together with an engine built with it."""
    candidate = job.work.network(job.parent)
    sha256 = {"candidate": file_sha256(candidate), "baseline": file_sha256(engines.NETWORK)}
    if sha256["candidate"] == sha256["baseline"]:
        raise ValueError("Bu aday zaten ana ağ.")
    binary = job.engine(candidate)
    job.note("Ana ağ ve motor değiştiriliyor.")
    engines.install(candidate, binary, {**sha256, "candidate-engine": file_sha256(binary)})
    job.note(f"Yeni ana ağ {sha256['candidate'][:12]}; eski ağ ve motor {engines.BACKUPS} içinde.",
             network_sha256=sha256["candidate"])
    job.work.prune()
