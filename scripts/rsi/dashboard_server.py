#!/usr/bin/env python
"""Strictly GET/HEAD-only static server for the Continuous RSI monitoring webpage.

Serves:
  /                       -> scripts/rsi/dashboard/index.html
  /api/summary.json       -> $RSI_STATE_DIR/dashboard-summary.json
  /api/heartbeat.json     -> $RSI_STATE_DIR/heartbeat.json
  /api/logs/<filename>    -> sanitized tail (<= 64 KiB) of $RSI_STATE_DIR/logs/<filename>

Never allows PUT, POST, DELETE, PATCH, or path traversal. All responses send
`Cache-Control: no-store` and `X-Content-Type-Options: nosniff`.
"""

from __future__ import annotations

import argparse
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
import re
from urllib.parse import unquote, urlsplit

DASHBOARD_DIR = Path(__file__).resolve().parent / "dashboard"
SAFE_LOG_NAME = re.compile(r"^[A-Za-z0-9._-]{1,128}$")
MAX_LOG_BYTES = 64 * 1024


def make_handler(state_dir: Path, dashboard_dir: Path = DASHBOARD_DIR):
    state_res = state_dir.resolve()
    dash_res = dashboard_dir.resolve()
    logs_res = (state_res / "logs").resolve()

    class ReadOnlyDashboardHandler(BaseHTTPRequestHandler):
        def _send_bytes(self, status: int, content_type: str, body: bytes, head_only: bool = False) -> None:
            self.send_response(status)
            self.send_header("Content-Type", content_type)
            self.send_header("Content-Length", str(len(body)))
            self.send_header("Cache-Control", "no-store")
            self.send_header("X-Content-Type-Options", "nosniff")
            self.send_header("Content-Security-Policy", "default-src 'self' 'unsafe-inline'; connect-src 'self'; img-src 'self' data:;")
            self.end_headers()
            if not head_only:
                self.wfile.write(body)

        def _serve_file(self, path: Path, content_type: str, head_only: bool, tail_bytes: int | None = None) -> None:
            if not path.is_file():
                self._send_bytes(HTTPStatus.NOT_FOUND, "text/plain; charset=utf-8", b"not found\n", head_only)
                return
            try:
                raw = path.read_bytes()
            except OSError:
                self._send_bytes(HTTPStatus.INTERNAL_SERVER_ERROR, "text/plain; charset=utf-8", b"read error\n", head_only)
                return
            if tail_bytes is not None and len(raw) > tail_bytes:
                raw = b"... [truncated] ...\n" + raw[-tail_bytes:]
            self._send_bytes(HTTPStatus.OK, content_type, raw, head_only)

        def _handle(self, head_only: bool) -> None:
            raw_path = unquote(urlsplit(self.path).path)
            if ".." in raw_path.split("/"):
                self._send_bytes(HTTPStatus.FORBIDDEN, "text/plain; charset=utf-8", b"forbidden\n", head_only)
                return
            if raw_path in ("/", "/index.html"):
                self._serve_file(dash_res / "index.html", "text/html; charset=utf-8", head_only)
                return
            if raw_path == "/api/summary.json":
                self._serve_file(state_res / "dashboard-summary.json", "application/json; charset=utf-8", head_only)
                return
            if raw_path == "/api/heartbeat.json":
                self._serve_file(state_res / "heartbeat.json", "application/json; charset=utf-8", head_only)
                return
            if raw_path.startswith("/api/logs/"):
                name = raw_path[len("/api/logs/"):]
                if not SAFE_LOG_NAME.match(name):
                    self._send_bytes(HTTPStatus.FORBIDDEN, "text/plain; charset=utf-8", b"invalid log name\n", head_only)
                    return
                candidate = (logs_res / name).resolve()
                if candidate.parent != logs_res:
                    self._send_bytes(HTTPStatus.FORBIDDEN, "text/plain; charset=utf-8", b"forbidden\n", head_only)
                    return
                self._serve_file(candidate, "text/plain; charset=utf-8", head_only, tail_bytes=MAX_LOG_BYTES)
                return
            self._send_bytes(HTTPStatus.NOT_FOUND, "text/plain; charset=utf-8", b"not found\n", head_only)

        def do_GET(self) -> None:
            self._handle(head_only=False)

        def do_HEAD(self) -> None:
            self._handle(head_only=True)

        def _reject_write(self) -> None:
            self._send_bytes(HTTPStatus.METHOD_NOT_ALLOWED, "text/plain; charset=utf-8", b"read-only server\n")

        do_POST = _reject_write
        do_PUT = _reject_write
        do_DELETE = _reject_write
        do_PATCH = _reject_write

        def log_message(self, fmt: str, *args) -> None:
            return

    return ReadOnlyDashboardHandler


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--host", default="127.0.0.1")
    ap.add_argument("--port", type=int, default=5185)
    ap.add_argument("--state-dir", type=Path, required=True)
    args = ap.parse_args()
    server = ThreadingHTTPServer((args.host, args.port), make_handler(args.state_dir))
    print(f"rsi-dashboard serving http://{args.host}:{args.port}/ (state={args.state_dir})", flush=True)
    server.serve_forever()
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
