"""Training data: selections from archives, self-play, teacher labels and confirmed mistakes."""

from __future__ import annotations

from argparse import Namespace
from collections import Counter
from concurrent.futures import ProcessPoolExecutor, ThreadPoolExecutor
from functools import partial
from itertools import islice
import json
from pathlib import Path
import tempfile
from typing import Any, Iterator, NamedTuple, Sequence

import chess
import numpy as np

from files import atomic_json, atomic_npy, atomic_text, file_identity, require_file, run_checked, unchanged
import sbin_tool
from sbin_tool import Dataset, RECORD
import teacher


# Selection from archives

def _phase_quotas(args: Namespace, rng: np.random.Generator) -> dict[str, int]:
    """The target divided by --phase-dist or at random; the largest remainders are rounded up."""
    if args.random_dist:
        floors = np.array([0.15, 0.15, 0.10, 0.05])
        weights = floors + (1.0 - floors.sum()) * rng.dirichlet([2.0, 2.0, 1.5, 1.0])
    else:
        weights = np.array(args.phase_dist) / sum(args.phase_dist)
    ideal = weights * args.target
    quotas = np.floor(ideal).astype(np.int64)
    quotas[np.argsort(quotas - ideal, kind="stable")[:args.target - quotas.sum()]] += 1
    return dict(zip(sbin_tool.PHASES, quotas.tolist()))


def _require_cp(args: Namespace, records: np.ndarray, source: Path) -> None:
    """Records from games and puzzles have no evaluation, and as centipawns all of them would mean 50%."""
    if args.sbin_labels == "wdl":
        if args.wdl_lambda:
            raise ValueError("--wdl-lambda yalnızca --sbin-labels cp ile kullanılır.")
        return
    sample = records["eval"][::max(1, len(records) // 2048)]
    if np.count_nonzero(sample) < max(1, len(sample) // 100):
        raise ValueError(f"{source.name} CP etiketi taşımıyor; --sbin-labels wdl kullanın.")


def _offsets(args: Namespace, source: dict[str, Any]) -> dict[str, Any]:
    """Where earlier runs stopped reading this source."""
    if not args.offset_file.is_file():
        return {"source": source}
    offsets = json.loads(args.offset_file.read_text())
    if offsets["source"] != source and not args.reset_offset and args.skip_lines is None:
        raise ValueError("Kaynak değişti; --reset-offset veya --skip-lines kullanın.")
    return offsets if offsets["source"] == source else {"source": source}


def _first_record(args: Namespace, name: str, source: dict[str, Any], count: int, rng: np.random.Generator) -> int:
    if args.no_offset + args.reset_offset + (args.skip_lines is not None) > 1:
        raise ValueError("--no-offset, --reset-offset ve --skip-lines birlikte kullanılamaz.")
    if args.no_offset:
        return int(rng.integers(count))
    first = 0 if args.reset_offset else args.skip_lines
    if first is None:
        first = _offsets(args, source).get(name, 0)
    if first >= count:
        raise ValueError(f"Başlangıç kaydı kaynağın dışında: {first:,}/{count:,}")
    return first


def _store_offset(args: Namespace, name: str, source: dict[str, Any], next_record: int) -> None:
    if not args.no_offset:
        atomic_json(args.offset_file, {**_offsets(args, source), name: next_record})


def _publish_selection(args: Namespace, output: Path, records: np.ndarray, target: int,
                       report: dict[str, Any], rng: np.random.Generator) -> None:
    """Shuffles and writes a selection, with a report of how it was made."""
    if len(records) < (1 if args.allow_short_dataset else target):
        raise RuntimeError(f"Kaynakta yalnızca {len(records):,}/{target:,} uygun konum var"
                           + ("." if args.allow_short_dataset else "; kısmi veri için --allow-short-dataset kullanın."))
    sbin_tool.write_dataset(output, Dataset(rng.permutation(records)))
    atomic_json(output.with_suffix(".extract.json"), {**report, "target": target, "output": file_identity(output)})
    skipped = ", ".join(f"{name}={report[name]:,}" for name in ("invalid", "duplicate", "mate", "check", "tactical")
                        if report[name])
    print(f"{output}: {len(records):,} konum" + (f"; atlanan {skipped}" if skipped else ""))


def extract(args: Namespace) -> None:
    """Unique positions of an archive: with phase quotas, or sacrifices and sharp positions after puzzles."""
    source = require_file(args.source, "Eval SBIN kaynağı")
    output = sbin_tool.dataset_output(args.output, source)
    rng = np.random.default_rng(args.seed)
    offset_name = f"{args.phase}_offset"
    with unchanged(source, "Eval SBIN kaynağı") as identity:
        archive = sbin_tool.open_records(source)
        _require_cp(args, archive, source)
        start = _first_record(args, offset_name, identity, len(archive), rng)
        report = {"phase": args.phase, "source": identity, "seed": args.seed, "start_after": start,
                  "label_source": args.sbin_labels, "wdl_lambda": args.wdl_lambda}
        labels = (args.sbin_labels == "cp", args.wdl_lambda)
        if args.phase == "base":
            quotas = _phase_quotas(args, rng)
            records, stats = sbin_tool.select_base(archive, start, quotas, args.base_filters, *labels)
            report |= {"filters": args.base_filters, "phase_dist": quotas}
        else:
            puzzles, rows = np.empty(0, RECORD), np.empty(0, np.int64)
            if args.puzzle_ratio:
                pool = require_file(args.puzzles, "Feda bulmaca havuzu")
                puzzles = sbin_tool.open_records(pool)
                rows = rng.choice(len(puzzles), min(int(args.target * args.puzzle_ratio), len(puzzles)), replace=False)
                report["puzzles"] = file_identity(pool)
            records, stats = sbin_tool.select_aggressive(puzzles, rows, archive, start, args.target, args.sac_ratio,
                                                         args.augment_mirror, args.aggressive_filters, *labels)
            report["filters"] = args.aggressive_filters
    _publish_selection(args, output, records, args.target, report | stats, rng)
    _store_offset(args, offset_name, identity, stats["next_offset"])


def prepare(args: Namespace) -> None:
    """Aggressive data from the sacrifice puzzles alone, with their stored labels."""
    source = require_file(args.puzzles, "Feda bulmaca havuzu")
    output = sbin_tool.dataset_output(args.output, source)
    rng = np.random.default_rng(args.seed)
    puzzles = sbin_tool.open_records(source)
    target = args.target or len(puzzles)
    records, stats = sbin_tool.select_aggressive(puzzles, rng.permutation(len(puzzles)), np.empty(0, RECORD), 0, target,
                                                 1.0, False, args.aggressive_filters, False, 0.0)
    _publish_selection(args, output, records, target, {"phase": "aggressive", "source": file_identity(source),
                       "seed": args.seed, "label_source": "wdl", "filters": args.aggressive_filters} | stats, rng)


def mine(args: Namespace) -> None:
    """The positions of a pool where the network is furthest from the labels."""
    import nnue_model

    source = require_file(args.source, "Eval SBIN kaynağı")
    output = sbin_tool.dataset_output(args.output, source)
    network = require_file(args.model, "Referans ağ")
    if args.pool_size < args.target:
        raise ValueError("--pool-size en az --target kadar olmalı.")
    rng = np.random.default_rng(args.seed)
    with unchanged(source, "Eval SBIN kaynağı") as identity, unchanged(network, "Referans ağ") as model_identity:
        archive = sbin_tool.open_records(source)
        _require_cp(args, archive, source)
        start = position = _first_record(args, "hard_offset", identity, len(archive), rng)
        model = nnue_model.load_model(network).to(nnue_model.pick_device(args.device))
        skipped: Counter[str] = Counter()
        seen: set[int] = set()
        pool, errors = [], []
        scanned = 0
        while len(seen) < args.pool_size:
            if scanned == len(archive):
                raise RuntimeError(f"Kaynakta yalnızca {len(seen):,} uygun benzersiz konum var; --pool-size küçültün.")
            chunk = np.array(archive[position:position + min(1 << 18, len(archive) - scanned)])
            reasons = sbin_tool.screen(chunk, args.base_filters)
            rows = sbin_tool.new_rows(chunk, np.flatnonzero(reasons == 0).tolist(), seen, args.pool_size)
            if len(seen) == args.pool_size:
                chunk, reasons = chunk[:rows[-1] + 1], reasons[:rows[-1] + 1]
            skipped.update(sbin_tool.STAT_NAMES[reason] for reason in reasons[reasons > 0])
            skipped["duplicate"] += int(np.count_nonzero(reasons == 0)) - len(rows)
            if rows:
                usable = chunk[rows]
                if args.sbin_labels == "cp":
                    sbin_tool.calibrate_labels(usable, args.wdl_lambda)
                labels = sbin_tool.for_white(usable, usable["wdl"] / 65535, 1)
                errors.append(np.abs(nnue_model.expected_scores(model, usable) - labels))
                pool.append(position + np.array(rows))
            scanned += len(chunk)
            position = (position + len(chunk)) % len(archive)
        rows, error = np.concatenate(pool), np.concatenate(errors)
        hardest = np.argpartition(error, -args.target)[-args.target:]
        rows = np.sort(rows[hardest])
        records = archive[rows]
    if args.sbin_labels == "cp":
        sbin_tool.calibrate_labels(records, args.wdl_lambda)
    sbin_tool.write_dataset(output, Dataset(records))
    atomic_npy(output.with_suffix(".rows.npy"), rows)
    before, after = float(error.mean()), float(error[hardest].mean())
    atomic_json(output.with_suffix(".extract.json"), {
        "phase": "mine", "source": identity, "model": model_identity, "output": file_identity(output),
        "label_source": args.sbin_labels, "wdl_lambda": args.wdl_lambda, "filters": args.base_filters,
        "target": args.target, "pool_size": args.pool_size, "start_after": start, "next_offset": position,
        **skipped, "mean_pool_error": before, "mean_hard_error": after})
    _store_offset(args, "hard_offset", identity, position)
    print(f"{output}: {len(records):,} zor konum; ortalama hata havuzda {before:.4f}, seçilende {after:.4f}")


# Self-play

class Game(NamedTuple):
    seed: int
    first: int   # record
    length: int  # in records
    random: frozenset[int]  # records of the game after which a random move was played


def _games(text: str, count: int) -> list[Game]:
    """The games of a self-play dataset; together they cover all records."""
    games = []
    for line in text.splitlines():
        seed, first, length, _, _, *random = line.split()
        games.append(Game(int(seed), int(first), int(length), frozenset(map(int, random))))
    end = 0
    for game in games:
        if game.first != end or game.length < 1:
            break
        end += game.length
    if end != count:
        raise ValueError("Oyun kayıtları veri setiyle uyuşmuyor.")
    return games


def _opening_groups(records: np.ndarray, games: str) -> np.ndarray:
    """One group for the records of all games that start from the same position."""
    played = _games(games, len(records))
    return np.repeat(sbin_tool.group_keys(records[[game.first for game in played]]), [game.length for game in played])


def datagen(args: Namespace) -> None:
    """Games of an engine against itself, played by its selfplay command in parallel processes."""
    engine = require_file(args.engine, "Self-play motoru")
    output = sbin_tool.dataset_output(args.output)
    teacher.search_limit(args.depth, args.nodes)
    workers = min(args.concurrency, args.games)
    output.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(prefix="selfplay-", dir=output.parent) as directory:
        work = Path(directory)
        options = ["--stride", workers, "--max-moves", args.max_moves, "--random-chance", args.random_chance,
                   "--nodes", args.nodes or 2**64 - 1]
        if args.depth:
            options += ["--depth", args.depth]
        if args.book:
            atomic_text(work / "openings.fen", "\n".join(sbin_tool.load_openings(args.book)))
            options += ["--book", work / "openings.fen"]
        else:
            options += ["--opening-min", args.opening_moves[0], "--opening-max", args.opening_moves[1]]

        def play(index: int) -> tuple[Path, dict[str, Any]]:
            shard = work / f"{index}.sbin"
            return shard, json.loads(run_checked([engine, "selfplay", "--games", len(range(index, args.games, workers)),
                                                  "--seed", args.seed + index, *options, "--output", shard]))

        with ThreadPoolExecutor(workers) as pool:
            shards = [(shard, stats) for shard, stats in pool.map(play, range(workers)) if stats["positions"]]
        if not shards:
            raise RuntimeError("Self-play uygun konum üretmedi.")
        records = np.concatenate([sbin_tool.open_records(shard) for shard, _ in shards])
        games, first = [], 0
        for shard, stats in shards:
            for line in sbin_tool.games_path(shard).read_text().splitlines():
                seed, start, rest = line.split(maxsplit=2)
                games.append(f"{seed} {first + int(start)} {rest}\n")
            first += stats["positions"]
    text = "".join(games)
    sbin_tool.write_dataset(output, Dataset(records, _opening_groups(records, text)))
    atomic_text(sbin_tool.games_path(output), text)
    atomic_json(output.with_suffix(".datagen.json"), {
        "engine": file_identity(engine), "output": file_identity(output), "depth": args.depth, "nodes": args.nodes,
        "games": args.games, "max_moves": args.max_moves, "random_chance": args.random_chance, "seed": args.seed,
        "book": args.book and str(args.book), "opening_moves": None if args.book else args.opening_moves,
        "processes": [stats for _, stats in shards]})
    print(f"{output}: {len(games):,}/{args.games:,} oyundan {len(records):,} konum")


# Teacher labels

def label(args: Namespace) -> None:
    """Teacher scores for the first positions of a dataset, then the baseline's own scores for the next ones."""
    source = require_file(args.dataset, "Etiketlenecek SBIN")
    engine = require_file(args.engine, "Etiket motoru")
    output = sbin_tool.dataset_output(args.output or source.with_name(f"{source.stem}-lbl.sbin"), source)
    go = teacher.search_limit(args.depth, args.nodes)
    if args.label_calibration != "cp" and (args.wdl_lambda or args.cp_scale != sbin_tool.engine().scale):
        raise ValueError("--wdl-lambda ve --cp-scale yalnızca --label-calibration cp ile kullanılır.")
    with unchanged(source, "Etiketlenecek SBIN"):
        data = sbin_tool.read_dataset(source)
    filters = () if args.allow_tactical else sbin_tool.FILTERS
    rows = np.flatnonzero(sbin_tool.screen(data.records, filters) == 0)
    screened = len(data.records) - len(rows)
    teacher_count = args.limit or int(len(rows) / (1 + args.replay_ratio))
    replay_count = round(teacher_count * args.replay_ratio)
    if not 0 < teacher_count + replay_count <= len(rows):
        raise ValueError(f"{teacher_count + replay_count:,} konum gerekli, süzmeden sonra {len(rows):,} konum var.")
    rows = rows[:teacher_count + replay_count]
    records = data.records[rows]
    taught, replayed = records[:teacher_count], records[teacher_count:]

    labels: list[teacher.Label] = []
    for part in teacher.label_positions(engine, go, sbin_tool.unpack_fens(taught), args.concurrency):
        labels += part
        if args.verbose:
            print(f"  {len(labels):,}/{teacher_count:,}", flush=True)
    taught["eval"] = sbin_tool.for_white(taught, np.array([label.cp for label in labels]))
    if args.label_calibration == "cp":
        sbin_tool.calibrate_labels(taught, args.wdl_lambda, args.cp_scale)
    elif args.label_calibration == "teacher_wdl":
        if any(label.expected is None for label in labels):
            raise RuntimeError(f"Öğretmen WDL bildirmiyor (UCI_ShowWDL): {engine}")
        expected = np.array([label.expected for label in labels])
        taught["wdl"] = np.rint(sbin_tool.for_white(taught, expected, 1) * 65535)
    report = {"source": file_identity(source), "engine": file_identity(engine), "depth": args.depth,
              "nodes": args.nodes, "label_calibration": args.label_calibration, "cp_scale": args.cp_scale,
              "wdl_lambda": args.wdl_lambda, "teacher_positions": teacher_count, "replay_positions": replay_count,
              "screened_positions": screened, "mean_abs_cp": float(np.abs(taught["eval"]).mean())}
    if replay_count:
        import nnue_model

        baseline = require_file(args.baseline, "Taban ağ")
        nnue_model.label_with_network(replayed, baseline, args.device)
        report["baseline"] = file_identity(baseline)
    sbin_tool.write_dataset(output, Dataset(records, None if data.groups is None else data.groups[rows],
                                            np.repeat(np.array([1, 0], np.uint8), (teacher_count, replay_count))))
    atomic_json(output.with_suffix(".label.json"), {**report, "output": file_identity(output)})
    print(f"{output}: {teacher_count:,} öğretmen + {replay_count:,} koruma konumu"
          + (f"; süzülen {screened:,}" if screened else ""))


# Mistakes in self-play

MOVES_PER_TEACHER = 256  # checked by one process before it is replaced

def _played_moves(records: np.ndarray, game: Game) -> Iterator[dict[str, Any]]:
    """The engine's own moves in a game that can be checked, each with the record of the position it led to.

    Self-play leaves out repeated positions; a game counts only up to its first gap, so that
    the history of every move is complete. The engine does not evaluate positions in check, and
    moves close to the fifty-move limit are often forced.
    """
    fens = sbin_tool.unpack_fens(records[game.first:game.first + game.length])
    board = chess.Board(fens[0])
    for index, fen in enumerate(fens[1:]):
        after = chess.Board(fen)
        move = _move_between(board, after)
        if move is None:
            return
        if (index not in game.random and board.fullmove_number >= 5 and board.halfmove_clock < 70
                and not after.is_check()):
            yield {"row": game.first + index + 1, "game": game.seed, "start": fens[0],
                   "history": tuple(board.move_stack), "move": move}
        board.push(move)


def _move_between(board: chess.Board, after: chess.Board) -> chess.Move | None:
    ours, theirs = board.occupied_co[board.turn], after.occupied_co[board.turn]
    for move in board.generate_legal_moves(ours & ~theirs):
        if theirs >> move.to_square & 1:
            child = board.copy(stack=False)
            child.push(move)
            if child.fen() == after.fen():
                return move
    return None


def _mistakes_among(path: Path, screen_nodes: int, nodes: int, min_loss: float,
                    items: Sequence[dict[str, Any]]) -> list[dict[str, Any]]:
    """The moves that a new teacher process confirms as mistakes, with its results."""
    found = []
    with teacher.open_teacher(path) as engine:
        for item in items:
            board = chess.Board(item["start"])
            for move in item["history"]:
                board.push(move)
            result = teacher.check_move(partial(teacher.search, engine), board, item["move"],
                                        screen_nodes=screen_nodes, confirm_nodes=nodes, min_loss=min_loss)
            if result["status"] == "confirmed" and not result["best"]["check"]:
                found.append({**item, **result})
    return found


def mistakes(args: Namespace) -> None:
    """Positions after self-play moves that cost points and after the better moves, with the teacher's expected scores.

    Mistakes alone would teach that the side to move always stands better.
    """
    source = require_file(args.dataset, "Self-play SBIN")
    path = require_file(args.engine, "Öğretmen motoru")
    output = sbin_tool.dataset_output(args.output, source)
    games = require_file(sbin_tool.games_path(source), "Self-play oyun kayıtları").read_text()
    if not args.nodes or args.nodes <= args.screen_nodes:
        raise ValueError("--nodes gerekli ve --screen-nodes değerinden büyük olmalı.")
    with unchanged(source, "Self-play SBIN") as identity:
        records = sbin_tool.read_dataset(source).records
    filters = () if args.allow_tactical else sbin_tool.FILTERS
    keys, usable = sbin_tool.group_keys(records), sbin_tool.screen(records, filters) == 0

    def candidates() -> Iterator[dict[str, Any]]:
        seen = set()
        played = _games(games, len(records))
        for index in np.random.default_rng(args.seed).permutation(len(played)):
            for item in _played_moves(records, played[index]):
                if usable[item["row"]] and keys[item["row"]] not in seen:
                    seen.add(keys[item["row"]])
                    yield item

    found: list[dict[str, Any]] = []
    examined, moves = 0, candidates()
    with ProcessPoolExecutor(args.concurrency) as pool:  # threads of one Python process would wait for each other
        while len(found) < args.target:
            parts = [part for _ in range(args.concurrency) if (part := list(islice(moves, MOVES_PER_TEACHER)))]
            if not parts:
                break
            for part in pool.map(partial(_mistakes_among, path, args.screen_nodes, args.nodes, args.min_loss), parts):
                found += part
            examined += sum(map(len, parts))
            if args.verbose:
                print(f"  {examined:,} hamle, {len(found):,}/{args.target:,} hata", flush=True)
    found = found[:args.target]
    if len(found) < (1 if args.allow_short_dataset else args.target):
        raise RuntimeError(f"{examined:,} hamlede yalnızca {len(found):,}/{args.target:,} hata doğrulandı.")
    rows = [item["row"] for item in found]
    chosen = sbin_tool.pack_positions([(item[name]["fen"], item[name]["white_wdl"], item[name]["cp_white"])
                                       for name in ("played", "best") for item in found])
    kept = sbin_tool.screen(chosen, filters) == 0
    groups = np.tile(_opening_groups(records, games)[rows], 2)
    sbin_tool.write_dataset(output, Dataset(chosen[kept], groups[kept], np.ones(int(kept.sum()), np.uint8)))
    atomic_text(output.with_suffix(".moves.jsonl"), "".join(json.dumps({
        **item, "history": [move.uci() for move in item["history"]], "move": item["move"].uci()}) + "\n" for item in found))
    atomic_json(output.with_suffix(".mistakes.json"), {
        "source": identity, "output": file_identity(output), "teacher": file_identity(path),
        "screen_nodes": args.screen_nodes, "nodes": args.nodes, "min_loss": args.min_loss, "seed": args.seed,
        "examined": examined, "confirmed": len(found), "positions": int(kept.sum())})
    print(f"{output}: {examined:,} hamlede {len(found):,} doğrulanmış hata, {int(kept.sum()):,} konum")
