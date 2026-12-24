"""The games of a running match, read from what cutechess-cli logs with -debug all."""

from __future__ import annotations

import json
import re
import time
from typing import Any

import chess

import sbin_tool
from store import Row
from teacher import SCORE, WIN_CP
from workspace import Job

TRAFFIC = re.compile(r"\d+ ([<>])(\S+)\((\d+)\): (\S+) ?(.*)")
STARTED = re.compile(r"Started game (\d+) of \d+ \((\S+) vs (\S+)\)")
FINISHED = re.compile(r"Finished game (\d+) \(.*\): (\S+)")
FLUSH_SECONDS = 0.3


def _search(info: str, board: chess.Board) -> Row:
    """What teacher.search() returns, from an info line of the mover's engine."""
    words = info.split()
    depth, nodes, nps, milliseconds = (int(words[words.index(name) + 1]) for name in ("depth", "nodes", "nps", "time"))
    kind, value = SCORE.search(info).groups()
    score = int(value) if board.turn else -int(value)
    line = [chess.Move.from_uci(move) for move in words[words.index("pv") + 1:][:12]]
    mate = score if kind == "mate" else None
    return {"cp_white": score if mate is None else WIN_CP if mate > 0 else -WIN_CP, "mate_white": mate, "depth": depth,
            "nodes": nodes, "nps": nps, "seconds": milliseconds / 1000, "pv_san": board.variation_san(line)}


class Game:
    def __init__(self, game_id: int, white: str, fen: str) -> None:
        self.id, self.white, self.board = game_id, white, chess.Board(fen)
        self.history = fen.split()[:2]  # pieces and side to move, then the moves

    def push(self, move: chess.Move) -> None:
        self.history.append(move.uci())
        self.board.push(move)


class Player:
    """One engine process: the position it was given last, and what it thinks about it."""

    def __init__(self) -> None:
        self.history: list[str] = []
        self.game: Game | None = None
        self.lines: dict[str, str] = {}  # last exact line that starts with each move


class MatchReader:
    """Stores the games of a match with every move and the search behind it."""

    def __init__(self, job: Job, openings: list[str]) -> None:
        self.store, self.run_id, self.openings = job.store, job.id, openings
        self.families = sbin_tool.position_keys(openings)
        self.games: dict[int, Game] = {}
        self.players: dict[str, Player] = {}  # by the number of the engine process
        self.pending: list[tuple[Any, ...]] = []
        self.flushed = time.monotonic()

    def read(self, line: str) -> bool:
        """Whether a line is part of the talk with the engines, which this reader stores."""
        if match := TRAFFIC.match(line):
            direction, name, number, word, rest = match.groups()
            self._traffic(direction, name, self.players.setdefault(number, Player()), word, rest)
        elif match := STARTED.match(line):
            number, opening = int(match[1]), (int(match[1]) - 1) // 2
            game_id = self.store.write("INSERT INTO games(run_id, purpose, number, white, black, initial_fen, family) "
                                       "VALUES(?, 'match', ?, ?, ?, ?, ?)", self.run_id, number, match[2], match[3],
                                       self.openings[opening], str(self.families[opening]))
            self.games[number] = Game(game_id, match[2], self.openings[opening])
        elif match := FINISHED.match(line):
            self.flush()
            self.store.write("UPDATE games SET result = ? WHERE id = ?", match[2], self.games.pop(int(match[1])).id)
        if time.monotonic() - self.flushed > FLUSH_SECONDS:
            self.flush()
        return match is not None and match.re is TRAFFIC

    def _traffic(self, direction: str, name: str, player: Player, word: str, rest: str) -> None:
        if direction == ">" and word == "position":
            words = rest.split()  # fen, its six fields, moves, the moves
            player.history = words[1:3] + words[8:]
        elif direction == ">" and word == "go":
            player.game, player.lines = self._game(player.history, name), {}
        elif direction == "<" and word == "info" and " pv " in rest and "bound " not in rest:
            player.lines[rest.split(" pv ")[1].split()[0]] = rest
        elif direction == "<" and word == "bestmove":
            game, move = player.game, chess.Move.from_uci(rest.split()[0])
            fen, san = game.board.fen(), game.board.san(move)
            search = _search(player.lines[move.uci()], game.board) if move.uci() in player.lines else {}
            game.push(move)
            self.pending.append((game.id, len(game.board.move_stack), move.uci(), san, fen, game.board.fen(),
                                 json.dumps(search)))

    def _game(self, history: list[str], mover: str) -> Game:
        """The running game with this history and this engine to move."""
        for game in self.games.values():
            if game.history == history and (game.white == mover) == game.board.turn:
                return game
        raise RuntimeError(f"Maçtaki konum hiçbir oyuna ait değil: {' '.join(history)}")

    def flush(self) -> None:
        with self.store.connection() as db:
            db.executemany("INSERT INTO moves(game_id, ply, uci, san, fen_before, fen_after, search) "
                           "VALUES(?, ?, ?, ?, ?, ?, ?)", self.pending)
        self.pending, self.flushed = [], time.monotonic()
