#!/usr/bin/env python3
"""Local web panel for learning games, training, power tests and the network. Run with training/.venv/bin/python."""

from __future__ import annotations

import argparse
import hmac
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import json
from pathlib import Path
import secrets
import shutil
import signal
import sys
from typing import Any, Callable
from urllib.parse import parse_qs, urlsplit

import chess
import chess.svg

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE.parent))
from application import KINDS, Application  # noqa: E402  (needs the training folder above)
from files import advisory_lock  # noqa: E402
import options  # noqa: E402
from store import NotFound, Row  # noqa: E402

MIME = {".html": "text/html", ".js": "text/javascript", ".css": "text/css"}
PAGES = {path.name: path for path in (HERE / "web").iterdir() if path.suffix in MIME}
DOWNLOADS = ("candidate.nnue", "candidate.pt", "games.pgn", "match.pgn", "stages.json")
LARGEST_REQUEST = 16 * 1024 * 1024
POLICY = ("default-src 'self'; img-src 'self' data:; style-src 'self' 'unsafe-inline'; frame-ancestors 'none'; "
          "base-uri 'none'")
BOARD_COLORS = {"square light": "#e9edde", "square dark": "#8da58e", "margin": "#f5f5ef", "coord": "#687866"}


class Panel(ThreadingHTTPServer):
    def __init__(self, port: int, app: Application) -> None:
        super().__init__(("127.0.0.1", port), Handler)
        self.app, self.token = app, secrets.token_urlsafe(32)
        self.hosts = [f"{name}:{self.server_port}" for name in ("127.0.0.1", "localhost")]


class Handler(BaseHTTPRequestHandler):
    server: Panel

    def log_message(self, *_: Any) -> None:
        pass

    def do_GET(self) -> None:
        self._answer(self._get)

    def do_POST(self) -> None:
        self._answer(self._post)

    def _answer(self, respond: Callable[[], None]) -> None:
        try:
            if self.headers["Host"] not in self.server.hosts:
                raise PermissionError("Panel yalnızca bu bilgisayardan açılır.")
            respond()
        except ConnectionError:  # the browser has gone
            pass
        except (NotFound, OSError, RuntimeError, ValueError) as reason:
            status = {PermissionError: 403, NotFound: 404, RuntimeError: 409}.get(type(reason), 400)
            self._send(status, {"error": str(reason)})

    def _headers(self, status: int, mime: str, size: int, **more: str) -> None:
        self.send_response(status)
        headers = {"Content-Type": mime, "Content-Length": str(size), "Cache-Control": "no-store",
                   "X-Content-Type-Options": "nosniff", "Content-Security-Policy": POLICY, **more}
        for name, value in headers.items():
            self.send_header(name, value)
        self.end_headers()

    def _send(self, status: int, answer: Any, mime: str = "application/json") -> None:
        body = answer if isinstance(answer, bytes) else json.dumps(answer, ensure_ascii=False).encode()
        self._headers(status, f"{mime}; charset=utf-8", len(body))
        self.wfile.write(body)

    def _get(self) -> None:
        app, url = self.server.app, urlsplit(self.path)
        match url.path.strip("/").split("/"):
            case [name] if page := PAGES.get(name or "index.html"):
                self._send(200, page.read_bytes(), MIME[page.suffix])
            case ["api", "bootstrap"]:
                defaults = {name: {field: setting.default for field, setting in kind.settings.items()}
                            for name, kind in KINDS.items()}
                self._send(200, {"token": self.server.token, "defaults": defaults})
            case ["api", "state"]:
                self._send(200, app.state())
            case ["api", "runs", run_id]:
                self._send(200, app.detail(run_id))
            case ["api", "runs", run_id, "files", name] if name in DOWNLOADS:
                self._download(app.work.folder(app.store.one("runs", run_id)["id"]) / name)
            case ["api", "games", game_id]:
                self._send(200, app.store.game(int(game_id)))
            case ["api", "games", game_id, "board.svg"]:
                self._send(200, self._board(app.store.game(int(game_id)), int(parse_qs(url.query)["ply"][0])), "image/svg+xml")
            case _:
                raise NotFound("Bulunamadı.")

    def _download(self, path: Path) -> None:
        if not path.is_file():
            raise NotFound("Bu koşunun böyle bir dosyası yok.")
        with path.open("rb") as stream:
            self._headers(200, "application/octet-stream", path.stat().st_size,
                          **{"Content-Disposition": f'attachment; filename="{path.name}"'})
            shutil.copyfileobj(stream, self.wfile)

    @staticmethod
    def _board(game: Row, ply: int) -> bytes:
        """The position after a number of moves."""
        if not 0 <= ply <= len(game["moves"]):
            raise NotFound(f"Oyunda {ply} yarım hamle yok.")
        move = game["moves"][ply - 1] if ply else None
        board = chess.Board(move["fen_after"] if move else game["initial_fen"])
        return chess.svg.board(board, size=600, lastmove=chess.Move.from_uci(move["uci"]) if move else None,
                               colors=BOARD_COLORS).encode()

    def _post(self) -> None:
        app, headers = self.server.app, self.headers
        if not hmac.compare_digest(headers.get("X-Suite-Token", ""), self.server.token):
            raise PermissionError("Panel yeniden başlatılmış; sayfayı yenileyin.")
        if headers.get("Origin", "") not in ("", *(f"http://{host}" for host in self.server.hosts)):
            raise PermissionError("Başka bir sayfadan gelen istek kabul edilmez.")
        length = int(headers.get("Content-Length", "0"))
        if headers.get_content_type() != "application/json" or not 0 < length <= LARGEST_REQUEST:
            raise ValueError(f"En çok {LARGEST_REQUEST // 2**20} MB JSON gerekli.")
        request = json.loads(self.rfile.read(length))
        if type(request) is not dict:
            raise ValueError("Bir JSON nesnesi gerekli.")
        answer: Any = {}
        match urlsplit(self.path).path.strip("/").split("/"):
            case ["api", "runs"]:
                answer = {"id": app.start(request)}
            case ["api", "stop"]:
                app.stop()
            case ["api", "delete"]:
                app.delete(request)
            case ["api", "moves", move_id, "select"]:
                app.select(int(move_id), request)
            case ["api", "network", "inspect"]:
                answer = app.inspect(request)
            case _:
                raise NotFound("Bulunamadı.")
        self._send(200, answer)


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    parser.add_argument("--port", type=options.INDEX, default=8765, help="panelin portu; 0 boş bir port seçer")
    parser.add_argument("--data-dir", type=options.path, default=HERE / "data",
                        help="koşuların, ağ kopyalarının ve motorların klasörü")
    parser.add_argument("--teacher", type=options.path, default=HERE.parent / "stockfish",
                        help="hamleleri denetleyen UCI motoru")
    args = parser.parse_args()
    with advisory_lock(args.data_dir / "suite.lock"):
        app = Application(args.data_dir, args.teacher)
        with Panel(args.port, app) as server:
            for number in (signal.SIGINT, signal.SIGTERM):  # also if it was started with SIGINT ignored, as in the background
                signal.signal(number, signal.default_int_handler)
            print(f"Stallion paneli: http://127.0.0.1:{server.server_port}", flush=True)
            try:
                server.serve_forever()
            except KeyboardInterrupt:
                pass
            finally:
                app.close()


if __name__ == "__main__":
    raise SystemExit(options.run(main))
