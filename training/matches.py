"""Matches between engines, and the promotion of a network that won twice."""

from __future__ import annotations

from argparse import Namespace
from datetime import datetime
import json
import math
from pathlib import Path
import re
import subprocess
from typing import Any, NamedTuple, Sequence

from engines import BACKUPS, MEASURED, embedded_engine, install, source_fingerprint
from files import atomic_json, atomic_path, atomic_text, file_sha256, require_file
import pgn_reports
import sbin_tool

ROOT = Path(__file__).resolve().parent
STALLION_OPTIONS = (*(f"option.{name}={value}" for name, value in MEASURED.items()), "option.Hash=64")
SPRT_ELO = 15.0  # Elo gain that an SPRT looks for, against none
ALPHA, BETA = 0.01, 0.05  # risks of an SPRT: to pass a network without the gain, and to fail one with it
FAILURE = re.compile(r"loses on time|disconnect|illegal move|illegal game|forfeit|connection stall|stalled connection|"
                     r"crash|segmentation|load failed|no move|aborted|error", re.I)


class Player(NamedTuple):
    name: str
    command: Sequence[str | Path]  # program and its arguments
    options: Sequence[str] = STALLION_OPTIONS


class Score:
    """The score in cutechess-cli's output, what makes it worthless, and the decision of an SPRT for a gain of `sprt` Elo.

    The first bound that the ratio reaches decides. cutechess-cli stops there but still counts the games that end
    meanwhile, so that the ratio in its last report can be back inside the bounds.
    """

    def __init__(self, first: str, sprt: float | None) -> None:
        self.first, self.gain = first, sprt
        self.wins = self.losses = self.draws = 0
        self.sprt = "INCONCLUSIVE" if sprt else None
        self.failures: list[str] = []

    @property
    def games(self) -> int:
        return self.wins + self.losses + self.draws

    @property
    def share(self) -> float:
        return (self.wins + self.draws / 2) / self.games

    def read(self, line: str) -> bool:
        """Whether this line changed the score."""
        if FAILURE.search(line):
            self.failures.append(line.strip())
        match = re.match(rf"Score of {re.escape(self.first)} vs .*: (\d+) - (\d+) - (\d+) ", line)
        if match:
            self.wins, self.losses, self.draws = map(int, match.groups())
            if self.sprt == "INCONCLUSIVE":
                ratio = sprt_ratio(self.wins, self.losses, self.draws, self.gain)
                if ratio >= math.log((1 - BETA) / ALPHA):
                    self.sprt = "PASSED"
                elif ratio <= math.log(BETA / (1 - ALPHA)):
                    self.sprt = "FAILED"
        return match is not None

    def require_complete(self, games: int) -> None:
        if self.failures:
            raise RuntimeError("Motor veya zaman hatası var; maç geçersiz: " + "; ".join(self.failures[:5]))
        if not self.games or (self.games != games and self.sprt not in ("PASSED", "FAILED")):
            raise RuntimeError(f"Eksik maç: {self.games}/{games} oyun tamamlandı.")


def sprt_options(elo: float) -> list[str]:
    return ["-sprt", "elo0=0", f"elo1={elo:g}", f"alpha={ALPHA:g}", f"beta={BETA:g}"]


def sprt_ratio(wins: int, losses: int, draws: int, elo: float) -> float:
    """cutechess-cli's log-likelihood ratio of a gain of `elo` against none, by the BayesElo model."""
    counts = wins + 0.5, losses + 0.5, draws + 0.5
    win, loss = (count / sum(counts) for count in counts[:2])
    draw_elo = 200 * math.log10((1 - loss) / loss * (1 - win) / win)
    x = 10 ** (-draw_elo / 400)

    def chances(gain: float) -> tuple[float, float, float]:
        won, lost = (1 / (1 + 10 ** ((draw_elo - sign * gain) / 400)) for sign in (1, -1))
        return won, lost, 1 - won - lost

    gained, none = chances(elo * (1 + x) ** 2 / (4 * x)), chances(0)
    return sum(count * math.log(p / q) for count, p, q in zip(counts, gained, none))


def elo_difference(share: float) -> float:
    share = min(max(share, 1e-9), 1 - 1e-9)
    return 400 * math.log10(share / (1 - share))


def cutechess_command(program: Path, players: Sequence[Player], *, limits: Sequence[str], games: int, concurrency: int,
                      seed: int, pgn: Path, book: Path | None, order: str, sprt: float | None) -> list[str]:
    command = [str(program)]
    for name, (engine, *arguments), options in players:
        command += ["-engine", f"cmd={engine}", *(f"arg={argument}" for argument in arguments), f"name={name}", *options]
    command += ["-each", "proto=uci", *limits, "timemargin=100", "-rounds", str(games // 2), "-games", "2", "-repeat",
                "-recover", "-concurrency", str(concurrency), "-draw", "movenumber=40", "movecount=8", "score=10",
                "-resign", "movecount=3", "score=600", "-srand", str(seed), "-pgnout", str(pgn)]
    if book:
        command += ["-openings", f"file={book}", "format=epd", f"order={order}"]
    return command + (sprt_options(sprt) if sprt else [])


def write_openings(path: Path, fens: Sequence[str]) -> None:
    atomic_text(path, "".join(" ".join(fen.split()[:4]) + f' id "{number}";\n' for number, fen in enumerate(fens, 1)))


def _play(args: Namespace, players: Sequence[Player], limits: Sequence[str],
          sprt: float | None) -> tuple[Score, dict[str, Any]]:
    """Plays a match; the record names everything that went into it."""
    pgn = args.pgnout
    if pgn.exists():
        raise ValueError(f"PGN zaten var; yeni bir --pgnout verin: {pgn}")
    if args.games % 2:
        raise ValueError("Her açılış iki renkle oynanır; --games çift olmalı.")
    book = None
    if args.book:
        book = pgn.with_suffix(".openings.epd")
        write_openings(book, sbin_tool.load_openings(args.book))
    command = cutechess_command(require_file(args.cutechess, "cutechess-cli"), players, limits=limits,
                                games=args.games, concurrency=args.concurrency, seed=args.seed, pgn=pgn, book=book,
                                order="random", sprt=sprt)
    score = Score(players[0].name, sprt)
    pgn.parent.mkdir(parents=True, exist_ok=True)
    with (pgn.with_suffix(".log").open("w") as log,
          subprocess.Popen(command, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True) as process):
        try:
            for line in process.stdout:
                log.write(line)
                score.read(line)
                if args.verbose:
                    print(line, end="", flush=True)
        except BaseException:
            process.terminate()
            raise
    if process.returncode and score.sprt not in ("PASSED", "FAILED"):  # it can crash while it stops the last games
        raise RuntimeError(f"cutechess-cli başarısız oldu ({process.returncode}); günlük: {pgn.with_suffix('.log')}")
    score.require_complete(args.games)
    return score, {"wins": score.wins, "losses": score.losses, "draws": score.draws, "score": round(score.share, 4),
                   "elo": round(elo_difference(score.share), 1), "pgn": str(pgn), "pgn_sha256": file_sha256(pgn),
                   "openings": book and str(book), "command": command}


def _embedded(args: Namespace, network: Path) -> Path:
    return embedded_engine(network, ROOT / "runs" / "engine-cache", args.engine_src)


def match(args: Namespace) -> bool:
    """Candidate against baseline, each inside its own engine; False if an SPRT or a promotion did not succeed."""
    if args.eas_gain is not None and not args.promote:
        raise ValueError("--eas-gain yalnızca --promote ile kullanılır.")
    if args.promote and not (args.sprt and args.confirmation and args.book):
        raise ValueError("--promote için --sprt, --book ve daha önce geçilmiş bir testin --confirmation JSON'u gerekli.")
    networks = {"candidate": require_file(args.candidate, "Aday ağ"), "baseline": require_file(args.baseline, "Taban ağ")}
    hashes = {name: file_sha256(path) for name, path in networks.items()}
    if hashes["candidate"] == hashes["baseline"]:
        raise ValueError("Aday ve taban ağ aynı.")
    engines = {name: _embedded(args, path) for name, path in networks.items()}
    hashes |= {f"{name}-engine": file_sha256(path) for name, path in engines.items()}
    hashes["engine-source"] = source_fingerprint(args.engine_src)
    limits = ["tc=inf", f"nodes={args.match_nodes}"] if args.match_nodes else [f"tc={args.tc}"]
    if args.promote:
        confirmation = json.loads(require_file(args.confirmation, "Doğrulama JSON'u").read_text())
        _require_confirmation(confirmation, hashes, args.book, args.sprt_elo)
    score, record = _play(args, [Player("Candidate", [engines["candidate"]]), Player("Baseline", [engines["baseline"]])],
                          limits, args.sprt_elo if args.sprt else None)
    record |= {"candidate": str(networks["candidate"]), "baseline": str(networks["baseline"]), "sha256": hashes,
               "sprt": score.sprt}
    atomic_json(args.json_out, record)
    eas = pgn_reports.eas_report(args.pgnout, args.assets)
    pgn_reports.write_eas_report(eas, args.pgnout.with_suffix(".eas.txt"))
    points = {item["engine"]: item["eas"] for item in eas["results"]}
    print(f"{args.json_out}: {score.wins}-{score.losses}-{score.draws}, Elo {record['elo']:+.1f}"
          + (f", SPRT {score.sprt}" if args.sprt else "")
          + f", EAS {points['Candidate']}'e karşı {points['Baseline']}")
    if args.sprt and score.sprt != "PASSED":
        return False
    if args.promote:
        if args.eas_gain is not None and not _gains_eas(args, Path(confirmation["pgn"])):
            return False
        _promote(args, record, engines["candidate"])
    return True


def gauntlet(args: Namespace) -> bool:
    """A few games against Stockfish at a fixed strength; matches against the own baseline miss shared weaknesses."""
    candidate = require_file(args.candidate, "Aday ağ")
    opponent = Player(f"SF{args.anchor_elo}", [require_file(args.stockfish, "Stockfish")],
                      ("option.Threads=1", "option.Hash=64", "option.UCI_LimitStrength=true",
                       f"option.UCI_Elo={args.anchor_elo}"))
    score, record = _play(args, [Player("Candidate", [_embedded(args, candidate)]), opponent],
                          [f"tc={args.tc}"], None)
    passed = score.share >= args.min_score
    atomic_json(args.json_out, {**record, "candidate": str(candidate), "sha256": {"candidate": file_sha256(candidate)},
                                "anchor_elo": args.anchor_elo, "min_score": args.min_score, "passed": passed})
    print(f"{args.json_out}: {score.wins}-{score.losses}-{score.draws} (%{100 * score.share:.1f}); "
          f"{'geçti' if passed else 'kaldı'}")
    return passed


# Promotion

def _openings(book: Path) -> set[int]:
    """The openings of a book, with those that only swap the colours counted as one."""
    return set(sbin_tool.position_keys(sbin_tool.load_openings(book)))


def _require_confirmation(record: dict[str, Any], hashes: dict[str, str], book: Path, elo: float) -> None:
    """The candidate must already have passed an SPRT with the same engines on other openings."""
    if record["sprt"] != "PASSED" or record["command"][-5:] != sprt_options(elo) or not record["openings"]:
        raise ValueError(f"Doğrulama testi, açılış kitabıyla geçilmiş bir SPRT değil: {record['pgn']}")
    if file_sha256(Path(record["pgn"])) != record["pgn_sha256"]:
        raise ValueError(f"Doğrulama testinin PGN'i sonradan değişmiş: {record['pgn']}")
    if record["sha256"] != hashes:
        raise ValueError("Doğrulama testi başka ağ veya motorla yapılmış.")
    if _openings(book) & _openings(Path(record["openings"])):
        raise ValueError("İki testin açılışları örtüşüyor; başka bir --book kullanın.")


def _gains_eas(args: Namespace, confirmation: Path) -> bool:
    """Whether the candidate's EAS over the games of both tests is at least --eas-gain percent higher."""
    both = args.pgnout.with_suffix(".both.pgn")
    with atomic_path(both) as temporary:
        temporary.write_bytes(confirmation.read_bytes() + b"\n" + args.pgnout.read_bytes())
    eas = pgn_reports.eas_report(both, args.assets)
    pgn_reports.write_eas_report(eas, both.with_suffix(".eas.txt"))
    points = {item["engine"]: item["eas"] for item in eas["results"]}
    gained = points["Candidate"] > points["Baseline"] * (1 + args.eas_gain / 100)
    print(f"{both}: EAS {points['Candidate']}'e karşı {points['Baseline']}; {'geçti' if gained else 'kaldı'}")
    return gained


def _promote(args: Namespace, record: dict[str, Any], tested_engine: Path) -> None:
    """Installs the tested network and engine."""
    install(args.candidate, tested_engine, record["sha256"], args.baseline, args.engine_src)
    atomic_json(BACKUPS / "promotion.json", {"time": datetime.now().isoformat(timespec="seconds"), **record})
    print(f"{args.baseline}: {args.candidate.name} yeni ana ağ; eski dosyalar {BACKUPS} içinde")
