"""PGN reports: Stefan Pohl's EAS, SGS (sacrifices) and IWS (interesting wins) tools, driven by pgn-extract."""

from __future__ import annotations

from argparse import Namespace
from contextlib import contextmanager
from itertools import count
from pathlib import Path
import re
import tempfile
from typing import Any, Iterator

from files import atomic_bytes, atomic_json, atomic_text, file_identity, require_file, run_checked

SIDES = {"white": ("w", "1-0"), "black": ("b", "0-1")}  # colour: tag letter and result of its wins
SACRIFICES = (1, 2, 3, 4, 5, 9)  # pawns given up at least; 9 is a queen
ENCODING = "latin-1"


class Selector:
    """Selections of games in temporary files."""

    def __init__(self, assets: Path, folder: Path) -> None:
        self.assets, self.folder = assets, folder
        self.program = require_file(assets / "pgn-extract", "pgn-extract")
        self.numbers = count()

    def new_file(self) -> Path:
        return self.folder / f"{next(self.numbers)}.pgn"

    def select(self, *arguments: str | Path) -> Path:
        """The games that pgn-extract selects."""
        target = self.new_file()
        target.touch()  # pgn-extract writes no file when it finds nothing
        run_checked([self.program, "--quiet", *arguments, "--output", target], cwd=self.folder)
        return target

    def join(self, *parts: Path) -> Path:
        target = self.new_file()
        texts = (part.read_text(ENCODING) for part in parts)
        target.write_text("".join(text if text.endswith("\n") else text + "\n" for text in texts if text), ENCODING)
        return target

    def pattern(self, option: str, name: str) -> str:
        """An option that reads a file of the assets folder."""
        return f"{option}{require_file(self.assets / name, 'pgn-extract deseni')}"

    def sacrifices(self, level: int, wins: dict[str, Path]) -> dict[str, Path]:
        """The games of each side's wins in which it gave up at least this much material."""
        return {side: self.select(self.sacrifice(level, side), path) for side, path in wins.items()}

    def sacrifice(self, level: int, side: str) -> str:
        return self.pattern("-y", f"queensac_{side}" if level == 9 else f"{level}_pawnsac_{side}")


@contextmanager
def _selector(assets: Path) -> Iterator[Selector]:
    with tempfile.TemporaryDirectory(prefix="stallion-pgn-") as folder:
        yield Selector(assets, Path(folder))


def _count(path: Path) -> int:
    with path.open(encoding=ENCODING) as stream:
        return sum(line.startswith("[Event ") for line in stream)


# EAS

def _percent(total: int, part: int) -> int:
    """Hundredths of a percent with the rounding of the EAS batch file."""
    return min(10_000, (1_000_000_000 // total * part // 10_000 + 5) // 10) if total else 0


def _average_moves(path: Path) -> int:
    """Average game length with the rounding of the EAS batch file: plies in hundredths, whole plies, moves."""
    games = _count(path)
    if not games:
        return 0
    plies = sum(map(int, re.findall(r'^\[PlyCount "(\d+)"\]', path.read_text(ENCODING), re.M)))
    return ((2 * plies * 100 + games) // (2 * games) + 50) // 100 // 2


def _engine_eas(work: Selector, name: str, games: Path, average: int, early_limit: int, short_limit: int) -> dict[str, Any]:
    games = work.select(f"-Tp{name}", games)
    draws = work.select("-Tr1/2-1/2", games)
    wins_by_side, errors = {}, 0
    for side, (tag, result) in SIDES.items():
        won = work.select(f"-T{tag}{name}", f"-Tr{result}", games)
        invalid = work.select("--tagsubstr", work.pattern("-t", "termination_error"), won)
        errors += _count(invalid)
        wins_by_side[side] = work.select(f"-c{invalid}", "-D", won)
    all_wins = work.join(*wins_by_side.values())
    wins, draw_count, moves = _count(all_wins), _count(draws), _average_moves(all_wins)

    # Bad draws end before an endgame or with more material, unless the engine was also behind.
    endgames = work.select(work.pattern("-z", "no_endgame_draws"), draws)
    ahead = [work.select(f"-T{tag}{name}", work.sacrifice(1, other), draws)
             for tag, other in (("w", "black"), ("b", "white"))]
    suspects = work.join(work.select(f"-c{endgames}", "-D", draws), *ahead)
    saved = work.join(*(work.select(f"-T{tag}{name}", work.sacrifice(1, side), suspects) for side, (tag, _) in SIDES.items()))
    bad_draws = _count(work.select(f"-c{saved}", "-D", suspects))
    good_percent = _percent(draw_count, draw_count - bad_draws) // 100

    short_wins, short_points, shorter = {}, 0, 0
    for offset, weight in ((20, 100), (15, 68), (10, 42), (5, 27), (0, 18)):
        limit = short_limit - offset
        short_wins[limit] = _count(work.select(f"-bu{limit}", all_wins))
        short_points += _percent(wins, short_wins[limit] - shorter) * weight
        shorter = short_wins[limit]

    # Each level is searched only inside the one before; a game counts for its largest sacrifice.
    levels, current = {}, wins_by_side
    for level in SACRIFICES:
        current = work.sacrifices(level, current)
        levels[level] = current
    # The batch file passes the limit in moves, plus 8, as a limit in plies.
    early = {side: work.select("--plylimit", str(early_limit + 8), path) for side, path in levels[1].items()}
    early_count = sum(map(_count, work.sacrifices(1, early).values()))
    early_percent = _percent(sum(map(_count, levels[1].values())), early_count)
    sacrifices, sacrifice_points, larger = {}, 0, None
    for level, weight in reversed(tuple(zip(SACRIFICES, (10, 50, 100, 150, 200, 250)))):
        found = work.join(*levels[level].values())
        sacrifices[level] = _count(work.select(*([f"-c{larger}"] if larger else []), "-D", found))
        sacrifice_points += _percent(wins, sacrifices[level]) * weight
        larger = found
    points = {"sacrifices": sacrifice_points, "short_wins": short_points, "early_sacrifices": (early_percent // 18) ** 2,
              "win_length": max(0, average - moves) * 5000, "good_draws": (good_percent**3 // 3000) ** 2}
    return {"engine": name, "eas": sum(points.values()), "wins": wins, "draws": draw_count, "average_moves": moves,
            "sacrifice_percent": _percent(wins, sum(sacrifices.values())) / 100,
            "early_sacrifice_percent": early_percent / 100, "short_win_percent": _percent(wins, shorter) / 100,
            "bad_draw_percent": _percent(draw_count, bad_draws) / 100, "sacrifices": sacrifices, "short_wins": short_wins,
            "points": points, "excluded_error_wins": errors, "sample_sufficient": wins >= 50 and draw_count >= 30}


def eas_report(pgn: Path, assets: Path) -> dict[str, Any]:
    """Port of EAS_Tool_V6.0.bat with its selections, nesting and integer arithmetic (sp-cc.de)."""
    pgn = require_file(pgn, "PGN")
    with _selector(assets) as work:
        games = work.select("--fixresulttags", "-C", "-N", "-V", "--plycount", pgn)
        names = set(re.findall(r'^\[(?:White|Black) "([^"]+)"\]', games.read_text(ENCODING), re.M))
        average = _average_moves(work.select("-Tr1-0", "-Tr0-1", games))
        early_limit = max(10, average // 2)
        short_limit = min(95, max(30, average - 15))
        results = [_engine_eas(work, name, games, average, early_limit, short_limit) for name in sorted(names)]
    results.sort(key=lambda item: item["eas"], reverse=True)
    return {"source": str(pgn), "metric": "EAS V6.0", "average_win_moves": average, "early_sacrifice_limit": early_limit,
            "short_win_limit": short_limit, "results": results}


def write_eas_report(report: dict[str, Any], output: Path) -> None:
    """The report as a table, and as JSON beside it."""
    lines = [f"EAS V6.0: {Path(report['source']).name}",
             f"Ortalama galibiyet {report['average_win_moves']} hamle; erken feda sınırı {report['early_sacrifice_limit']}, "
             f"kısa galibiyet sınırı {report['short_win_limit']} hamle", "",
             "Sıra  EAS puanı  Galibiyet  Ort. hamle  Feda %  Erken feda %  Kısa galibiyet %  Kötü beraberlik %  Motor"]
    for rank, item in enumerate(report["results"], 1):
        lines.append(f"{rank:4d}  {item['eas']:9d}  {item['wins']:9d}  {item['average_moves']:10d}  "
                     f"{item['sacrifice_percent']:6.2f}  {item['early_sacrifice_percent']:12.2f}  "
                     f"{item['short_win_percent']:16.2f}  {item['bad_draw_percent']:17.2f}  {item['engine']}"
                     + ("" if item["sample_sufficient"] else "  (en az 50 galibiyet ve 30 beraberlik gerekli)"))
    atomic_text(output, "\n".join(lines) + "\n")
    atomic_json(output.with_suffix(".json"), report)


def eas(args: Namespace) -> None:
    report = eas_report(args.pgn, args.assets)
    write_eas_report(report, args.output)
    print(f"{args.output}: " + ", ".join(f"{item['engine']} {item['eas']}" for item in report["results"]))


# Sacrifices

def sacrifices(args: Namespace) -> None:
    """Wins with a sacrifice, from the smallest to the largest kind."""
    pgn = require_file(args.pgn, "PGN")
    with _selector(args.assets) as work:
        wins = {side: work.select("--fixresulttags", "-bl15", f"-bu{args.max_moves}", f"-Tr{result}", pgn)
                for side, (_, result) in SIDES.items()}
        found = [work.select("-D", work.join(*work.sacrifices(level, wins).values()))
                 for level in ([args.sac_type] if args.sac_type else SACRIFICES)]
        result = work.select("-D", work.join(*found))
        atomic_bytes(args.output, result.read_bytes())
        print(f"{args.output}: {_count(result):,} oyun")


# Interesting wins

def _by_length(work: Selector, games: Path) -> Path:
    """The games in steps of ten moves of length."""
    bounds = [("-bu19",), *((f"-bu{low + 9}", f"-bl{low}") for low in range(20, 120, 10)), ("-bl120",)]
    return work.join(*(work.select(*bound, games) for bound in bounds))


def _annotated(work: Selector, games: Path, name: str) -> Path:
    """The games, sorted by length, with the tool's Annotator tag."""
    tag = require_file(work.assets / f"iws_anno_{name}", "IWS etiketi").read_text(ENCODING).strip()
    text = _by_length(work, games).read_text(ENCODING)
    text = re.sub(r'^\[Annotator .*\n', "", text, flags=re.M)
    target = work.new_file()
    target.write_text(re.sub(r"(^\[.*\n)(?!\[)", lambda last: f"{last[0]}{tag}\n", text, flags=re.M), ENCODING)
    return target


def iwins(args: Namespace) -> None:
    """Port of IWS_Tool V4.1: wins with a sacrifice, before an endgame or with unusual material."""
    pgn = require_file(args.pgn, "PGN")
    if not 30 <= args.max_moves <= 250:
        raise ValueError("--max-moves 30 ile 250 arasında olmalı.")
    very_interesting = args.output.with_name(f"{args.output.stem}-very{args.output.suffix}")
    with _selector(args.assets) as work:
        wins = {side: work.select(*([f"-T{tag}{args.player}"] if args.player else []), f"-bu{args.max_moves}",
                                  "--fixresulttags", f"-Tr{result}", "-C", "-N", "-V", pgn)
                for side, (tag, result) in SIDES.items()}
        games = work.join(*wins.values())
        levels, current = {}, wins
        for level in SACRIFICES:
            current = work.sacrifices(level, current)
            levels[level] = work.join(*current.values())
        found, larger = {}, None
        for level in reversed(SACRIFICES):
            unique = work.select(*([f"-c{larger}"] if larger else []), "-D", levels[level])
            found[f"{level}sac"] = _annotated(work, unique, f"{level}sac")
            larger = levels[level]
        endgames = work.select(work.pattern("-z", "no_endgame"), games)
        found["before_endgame"] = _annotated(work, work.select(f"-c{endgames}", "-D", games), "before_endgame")
        imbalance = work.select(work.pattern("-z", "imbalance"), games)
        found["material_imbalance"] = _annotated(work, imbalance, "material_imbalance")
        counts = {name: _count(path) for name, path in found.items()}
        for output, left_out in ((args.output, ()), (very_interesting, ("1sac", "material_imbalance"))):
            result = work.select("-D", work.join(*(path for name, path in found.items() if name not in left_out)))
            counts[output.name] = _count(result)
            atomic_bytes(output, result.read_bytes())
    atomic_json(args.output.with_suffix(".json"), {"pgn": file_identity(pgn), "max_moves": args.max_moves,
                                                   "player": args.player, "games": counts})
    print(f"{args.output}: {counts[args.output.name]:,} oyun; {very_interesting}: {counts[very_interesting.name]:,} oyun")
