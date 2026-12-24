"""The panel's database: runs, their games and the moves of the games."""

from __future__ import annotations

from contextlib import contextmanager
import json
from pathlib import Path
import sqlite3
from typing import Any, Iterator

# A run is deleted with the runs that have it as parent. `source` is the run whose games a run learned from.
SCHEMA = """
    CREATE TABLE IF NOT EXISTS runs (
        id TEXT PRIMARY KEY, kind TEXT NOT NULL, parent TEXT REFERENCES runs(id) ON DELETE CASCADE,
        source TEXT NOT NULL, state TEXT NOT NULL, created TEXT NOT NULL,
        config TEXT NOT NULL, summary TEXT NOT NULL DEFAULT '{}', error TEXT);
    CREATE TABLE IF NOT EXISTS games (
        id INTEGER PRIMARY KEY, run_id TEXT NOT NULL REFERENCES runs(id) ON DELETE CASCADE, purpose TEXT NOT NULL,
        number INTEGER NOT NULL, white TEXT NOT NULL, black TEXT NOT NULL, initial_fen TEXT NOT NULL,
        family TEXT NOT NULL, result TEXT NOT NULL DEFAULT '*');
    CREATE TABLE IF NOT EXISTS moves (
        id INTEGER PRIMARY KEY, game_id INTEGER NOT NULL REFERENCES games(id) ON DELETE CASCADE,
        ply INTEGER NOT NULL, uci TEXT NOT NULL, san TEXT NOT NULL, fen_before TEXT NOT NULL, fen_after TEXT NOT NULL,
        search TEXT NOT NULL, analysis TEXT NOT NULL DEFAULT '{}', selected INTEGER NOT NULL DEFAULT 1,
        UNIQUE(game_id, ply));
    CREATE INDEX IF NOT EXISTS games_run ON games(run_id);
"""
JSON_COLUMNS = {"config", "summary", "search", "analysis"}
# The moves of all games that a run learns from, with the number and family of their game.
MOVES = """SELECT moves.*, games.number AS game_number, games.family FROM moves JOIN games ON games.id = moves.game_id
           WHERE games.run_id = ? AND games.purpose = 'selfplay'"""
Row = dict[str, Any]


class NotFound(Exception):
    """The database has no such row."""


def _decoded(cursor: sqlite3.Cursor, row: tuple[Any, ...]) -> Row:
    return {name: json.loads(value) if name in JSON_COLUMNS else value
            for (name, *_), value in zip(cursor.description, row)}


class Store:
    """Every call opens its own connection, so all threads can use one store."""

    def __init__(self, path: Path) -> None:
        self.path = path
        with self.connection() as db:
            db.execute("PRAGMA journal_mode=WAL")
            db.executescript(SCHEMA)
            db.execute("UPDATE runs SET state = 'interrupted', error = 'Panel kapandığı için yarıda kaldı.' "
                       "WHERE state IN ('running', 'stopping')")

    @contextmanager
    def connection(self) -> Iterator[sqlite3.Connection]:
        """A connection whose changes are written together at the end of the block."""
        db = sqlite3.connect(self.path, timeout=30)
        try:
            db.row_factory = _decoded
            db.execute("PRAGMA foreign_keys=ON")
            with db:
                yield db
        finally:
            db.close()

    def query(self, sql: str, *values: Any) -> list[Row]:
        with self.connection() as db:
            return db.execute(sql, values).fetchall()

    def write(self, sql: str, *values: Any) -> int:
        """The id of an inserted row."""
        with self.connection() as db:
            return db.execute(sql, values).lastrowid

    def one(self, table: str, row_id: str | int) -> Row:
        for row in self.query(f"SELECT * FROM {table} WHERE id = ?", row_id):
            return row
        raise NotFound(f"Kayıt bulunamadı: {row_id}")

    def runs(self) -> list[Row]:
        """All runs, the newest first."""
        return self.query("SELECT * FROM runs ORDER BY created DESC")

    def summary(self, run_id: str, **changes: Any) -> None:
        """Adds to the summary of a run; a key with None is removed."""
        self.write("UPDATE runs SET summary = json_patch(summary, ?) WHERE id = ?", json.dumps(changes), run_id)

    def games(self, run_id: str, purpose: str) -> list[Row]:
        return self.query("SELECT * FROM games WHERE run_id = ? AND purpose = ? ORDER BY number", run_id, purpose)

    def game(self, game_id: int) -> Row:
        return {**self.one("games", game_id),
                "moves": self.query("SELECT * FROM moves WHERE game_id = ? ORDER BY ply", game_id)}

    def moves(self, run_id: str) -> list[Row]:
        return self.query(f"{MOVES} ORDER BY moves.id", run_id)

    def mistakes(self, source: Row) -> list[Row]:
        """The confirmed mistakes in the games of a run, the largest loss first.

        `verdict` is the teacher's check with the most nodes, which a stage analysis may have added
        as review. A mistake is usable for training if that check still proves the loss, and if the
        engine evaluates both positions with its network.
        """
        mistakes = self.query(f"{MOVES} AND analysis ->> 'status' = 'confirmed'", source["id"])
        for move in mistakes:
            verdict = move["analysis"].get("review", move["analysis"])
            proven = verdict["loss"] >= source["config"]["min_loss"]
            usable = proven and all(verdict[child]["nodes"] and not verdict[child]["check"] for child in ("best", "played"))
            move.update(verdict=verdict, loss=verdict["loss"], proven=proven, usable=usable)
        return sorted(mistakes, key=lambda move: -move["loss"])
