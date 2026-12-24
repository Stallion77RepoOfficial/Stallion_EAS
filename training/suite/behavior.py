"""What channels do in real positions: measurements over many games, and the engine without one channel."""

from __future__ import annotations

from collections import defaultdict
from functools import lru_cache
import hashlib
from itertools import chain, zip_longest
import math
from pathlib import Path
import tempfile
from typing import NamedTuple

import chess
import numpy as np

from engines import MEASURED, source_fingerprint
from network import Draft, centipawns, engine_with, require_board, selected
from nnue import ENGINE, Inference, require_arithmetic
import sbin_tool
from store import Row
import teacher
from workspace import Job, Workspace

CONCEPTS = ("Şah çevresinde saldırılan kare", "Merkezde saldırılan kare", "Geçer piyon")
SIGNIFICANCE = 0.05


class Sample(NamedTuple):
    fen: str
    family: str
    source: str


def _digest(text: str) -> str:
    """Puts things in an order that has nothing to do with chess."""
    return hashlib.sha256(text.encode()).hexdigest()


def _corpus(job: Job, count: int) -> list[Sample]:
    """Positions of the learning games, in turn from every family, and after them openings; each position once."""
    rows = [(row["fen"], row["family"], "Oyunlar") for row in job.store.query(
        "SELECT initial_fen AS fen, family FROM games WHERE purpose = 'selfplay' UNION ALL "
        "SELECT fen_after, family FROM moves JOIN games ON games.id = game_id WHERE purpose = 'selfplay'")]
    openings = sbin_tool.load_openings(sbin_tool.OPENINGS)
    rows += [(fen, str(key), "Açılışlar") for fen, key in zip(openings, sbin_tool.position_keys(openings))]
    records = sbin_tool.pack_positions([(fen, 0.5, 0) for fen, *_ in rows])
    quiet = np.flatnonzero(sbin_tool.screen(records, ["check"]) == 0)
    families: dict[str, dict[str, list[Sample]]] = {"Oyunlar": defaultdict(list), "Açılışlar": defaultdict(list)}
    for row in sbin_tool.new_rows(records, quiet, set(), len(rows)):
        sample = Sample(*rows[row])
        families[sample.source][sample.family].append(sample)
    chosen: list[Sample] = []
    for groups in families.values():
        ordered = [sorted(groups[family], key=lambda sample: _digest(sample.fen)) for family in sorted(groups, key=_digest)]
        for sample in chain.from_iterable(zip_longest(*ordered)):
            if len(chosen) == count:
                return chosen
            if sample and not chess.Board(sample.fen).is_game_over():
                chosen.append(sample)
    return chosen


# Concepts

def _concepts(board: chess.Board, color: chess.Color) -> tuple[int, int, int]:
    """How much of every concept a side has."""
    ring = chess.SquareSet(chess.BB_KING_ATTACKS[board.king(not color)])
    center = (chess.D4, chess.E4, chess.D5, chess.E5)
    pawns = [[(chess.square_file(square), chess.square_rank(square) * (1 if color else -1))
              for square in board.pieces(chess.PAWN, side)] for side in (color, not color)]
    passed = sum(not any(abs(enemy_file - file) <= 1 and enemy_rank > rank for enemy_file, enemy_rank in pawns[1])
                 for file, rank in pawns[0])
    return (sum(board.is_attacked_by(color, square) for square in ring),
            sum(board.is_attacked_by(color, square) for square in center), passed)


def _contrasts(board: chess.Board) -> dict[int, tuple[chess.Board, chess.Board]]:
    """For a concept the two quiet moves of one piece that change it most and leave the other concepts equal,
    as the positions with less and with more of it.

    These pairs match in the measured concepts only; other properties can still differ.
    """
    children = defaultdict(list)
    for move in sorted(board.legal_moves, key=chess.Move.uci):
        if board.piece_type_at(move.from_square) == chess.KING or board.is_capture(move) or move.promotion:
            continue
        child = board.copy(stack=False)
        child.push(move)
        if not child.is_check() and not child.is_game_over():
            children[move.from_square].append((_concepts(child, board.turn), child))
    pairs, gaps = {}, dict.fromkeys(range(len(CONCEPTS)), 0)
    for alternatives in children.values():
        for number, first in enumerate(alternatives):
            for second in alternatives[number + 1:]:
                changed = [concept for concept in gaps if first[0][concept] != second[0][concept]]
                if len(changed) == 1:
                    concept = changed[0]
                    less, more = sorted((first, second), key=lambda item: item[0][concept])
                    if more[0][concept] - less[0][concept] > gaps[concept]:
                        gaps[concept] = more[0][concept] - less[0][concept]
                        pairs[concept] = less[1], more[1]
    return pairs


# Statistics

@lru_cache(maxsize=None)
def _sign_p(positive: int, negative: int) -> float:
    """Exact two-sided sign test."""
    count = positive + negative
    return min(1.0, 2 * sum(math.comb(count, k) for k in range(min(positive, negative) + 1)) / 2**count)


def _direction(changes: np.ndarray) -> tuple[np.ndarray, np.ndarray, np.ndarray]:
    """For every channel the direction of its changes, its p value, and the number of changes other than 0."""
    positive, negative = (changes > 0).sum(axis=0), (changes < 0).sum(axis=0)
    p = np.array([_sign_p(*counts) for counts in zip(positive.tolist(), negative.tolist())])
    return np.sign(positive - negative), p, positive + negative


def _holm(p: np.ndarray) -> np.ndarray:
    """P values corrected for the number of tests."""
    order = np.argsort(p, axis=None)
    adjusted = np.empty(p.size)
    adjusted[order] = np.maximum.accumulate(np.minimum(1, p.flat[order] * np.arange(p.size, 0, -1)))
    return adjusted.reshape(p.shape)


def _associations(pairs: list[list[tuple[str, str, str, np.ndarray]]]) -> dict[str, np.ndarray]:
    """Which channels a concept drives: half of the families find a direction, and the other half must confirm it."""
    found, confirmed = [], []
    for records in pairs:
        changes = np.array([change for *_, change in records]).reshape(-1, ENGINE.hidden)
        discovery = np.array([int(_digest(family)[:8], 16) % 2 == 0 for family, *_ in records], bool)
        found.append((*_direction(changes[discovery]), discovery.sum()))
        confirmed.append((*_direction(changes[~discovery]), (~discovery).sum()))
    p = _holm(np.array([part[1] for part in confirmed]))
    direction = np.array([part[0] for part in confirmed])
    proven = ((p <= SIGNIFICANCE) & (np.array([part[1] for part in found]) <= SIGNIFICANCE)
              & (direction == np.array([part[0] for part in found])))
    return {"concept_status": np.where(proven, direction, 0), "concept_p": p,
            "concept_changes": np.array([part[2] for part in confirmed]),
            "concept_families": np.array([[part[3], other[3]] for part, other in zip(found, confirmed)]),
            "concept_examples": np.array([records[0][1:3] if records else ("", "") for records in pairs])}


# Jobs

def measure(job: Job) -> None:
    """How active every channel is, what the evaluation loses without it, and which concepts drive it."""
    draft, _ = selected(job.work, job.config)
    require_arithmetic(draft.tables)
    job.note("Konumlar seçiliyor.", engine_source=source_fingerprint())
    samples = _corpus(job, job.config["positions"])
    records = sbin_tool.pack_positions([(sample.fen, 0.5, 0) for sample in samples])
    cp, buckets = np.empty(len(samples), np.int64), np.empty(len(samples), np.int64)
    effects = np.empty((len(samples), ENGINE.hidden), np.int16)
    active, saturated, total = np.zeros((3, ENGINE.hidden), np.int64)
    pairs: list[list[tuple[str, str, str, np.ndarray]]] = [[] for _ in CONCEPTS]
    paired: list[set[str]] = [set() for _ in CONCEPTS]
    for number, sample in enumerate(samples):
        if number % 16 == 0:
            job.note(f"Konum {number} / {len(samples)}")
        inference = draft.infer(records, number)
        buckets[number] = inference.bucket
        cp[number] = centipawns(draft.raw(inference.terms.sum(), inference.deep, inference.bucket))
        effects[number] = cp[number] - centipawns(draft.without_each(inference))
        active += (inference.accumulator > 0).sum(axis=0)
        saturated += (inference.accumulator >= ENGINE.qa).sum(axis=0)
        total += inference.accumulator.sum(axis=0)
        if any(sample.family not in families for families in paired):
            for concept, boards in _contrasts(chess.Board(sample.fen)).items():
                if sample.family not in paired[concept]:
                    paired[concept].add(sample.family)
                    fens = [board.fen() for board in boards]
                    less, more = (_activation(draft.infer(sbin_tool.pack_positions([(fen, 0.5, 0)]), 0)) for fen in fens)
                    pairs[concept].append((sample.family, *fens, more - less))
    phases = 2 - np.digitize(buckets, (5, 11))  # in the order of network.PHASES
    impact, views = np.abs(effects), 2 * len(samples)
    np.savez_compressed(
        job.folder / "measurement.npz", fens=np.array([sample.fen for sample in samples]),
        sources=np.array([sample.source for sample in samples]), families=len({sample.family for sample in samples}), cp=cp,
        effects=effects, active=100 * active / views, saturated=100 * saturated / views, accumulator=total / views,
        impact=impact.mean(axis=0), phase_counts=np.bincount(phases, minlength=3),
        phase_impact=np.array([impact[phases == phase].mean(axis=0) if (phases == phase).any() else np.zeros(ENGINE.hidden)
                               for phase in range(3)]), **_associations(pairs))
    job.note(None)


def _activation(inference: Inference) -> np.ndarray:
    """The squared activations for the side that has just moved."""
    return np.clip(inference.accumulator[1], 0, ENGINE.qa) ** 2


@lru_cache(maxsize=1)
def _measurement(path: Path) -> dict[str, np.ndarray]:
    with np.load(path) as arrays:
        return dict(arrays)


def measured(work: Workspace, selection: Row, sha256: str) -> Row | None:
    """The newest measurement of a network: values of all channels for its map, and everything about one channel."""
    engine_source = source_fingerprint()
    for run in work.store.runs():
        config = run["config"]
        if (run["kind"] == "measure" and run["state"] == "completed" and run["summary"]["engine_source"] == engine_source
                and (config["base_sha256"], config["operations"]) == (sha256, selection["operations"])):
            break
    else:
        return None
    data, channel = _measurement(work.folder(run["id"]) / "measurement.npz"), selection["channel"]
    effects = data["effects"][:, channel].astype(int)
    examples = np.argsort(-np.abs(effects), kind="stable")[:3]
    return {
        "created": run["created"], "positions": len(effects), "families": int(data["families"]),
        "maps": {**{name: data[name].round(3).tolist() for name in ("active", "saturated", "impact")},
                 "concepts": data["concept_status"].tolist()},
        "channel": {"active": float(data["active"][channel]), "saturated": float(data["saturated"][channel]),
                    "accumulator": float(data["accumulator"][channel]), "impact": float(data["impact"][channel]),
                    "largest": int(np.abs(effects).max())},
        "phases": [{"positions": int(count), "impact": float(impact)}
                   for count, impact in zip(data["phase_counts"], data["phase_impact"][:, channel])],
        "examples": [{"fen": str(data["fens"][row]), "source": str(data["sources"][row]), "cp": int(data["cp"][row]),
                      "effect": int(effects[row])} for row in examples],
        "concepts": [{"name": name, "families": data["concept_families"][number].tolist(),
                      "status": int(data["concept_status"][number, channel]), "p": float(data["concept_p"][number, channel]),
                      "changes": int(data["concept_changes"][number, channel]),
                      "examples": data["concept_examples"][number].tolist()} for number, name in enumerate(CONCEPTS)]}


def probe(job: Job) -> None:
    """The move the engine chooses in a position with and without a channel, both judged by the teacher."""
    config, (draft, _) = job.config, selected(job.work, job.config)
    board = require_board(config["fen"])
    if board.is_game_over():
        raise ValueError("Kanal deneyi için sonuçlanmamış bir konum gerekli.")
    channel, nodes = config["channel"], config["nodes"]
    silenced = Draft(job.work.network(config["model_run_id"]), [*config["operations"], {"kind": "silence", "channel": channel}])
    if np.array_equal(silenced.outputs[..., channel], draft.outputs[..., channel]) and not draft.links(channel).any():
        raise ValueError("Bu kanalın hiçbir çıkışı yok; hamleye etkisi olamaz.")
    record = sbin_tool.pack_positions([(board.fen(), 0.5, 0)])
    results = []
    with (tempfile.TemporaryDirectory(prefix="probe-", dir=job.folder) as folder,
          teacher.open_teacher(job.work.teacher) as judge):
        for network in (draft, silenced):
            binary, sha256 = engine_with(job, network, Path(folder))
            job.note("Kanal deneyi çalışıyor.")
            with teacher.open_engine(binary, MEASURED) as engine:
                search, mirrored = (job.search(engine, position, nodes) for position in (board, board.mirror()))
            verdict = job.search(judge, board, 4 * nodes, root_moves=[chess.Move.from_uci(search["move"])])
            results.append({"network_sha256": sha256, "static_cp": int(centipawns(network.evaluate(record))[0]),
                            "move": search["move"], "nodes": search["nodes"], "mirror_move": mirrored["move"],
                            "white_wdl": verdict["white_wdl"]})
        best = job.search(judge, board, 4 * nodes)
    job.note(None, engine_source=source_fingerprint(),
             probe={"results": results, "teacher_move": best["move"], "teacher_nodes": 4 * nodes})
