#!/usr/bin/env python3
"""Serves the editor, the library and the scores to this computer only."""

import functools
import http.server
import pathlib
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
ALLOWED = ("/editor/", "/lib/", "/scores/")


class Handler(http.server.SimpleHTTPRequestHandler):
    extensions_map = {
        **http.server.SimpleHTTPRequestHandler.extensions_map,
        ".mjs": "text/javascript",
        ".wasm": "application/wasm",
        ".ly": "text/plain; charset=utf-8",
        ".ily": "text/plain; charset=utf-8",
    }

    def translate_path(self, path):
        resolved = pathlib.Path(super().translate_path(path)).resolve()
        allowed = any(resolved.is_relative_to(ROOT / a.strip("/")) for a in ALLOWED)
        return str(resolved if allowed else ROOT / "not-found")

    def end_headers(self):
        self.send_header("Cache-Control", "no-cache")
        super().end_headers()

    def log_message(self, *args):
        pass


port = int(sys.argv[1]) if len(sys.argv) > 1 else 8137
server = http.server.ThreadingHTTPServer(
    ("127.0.0.1", port), functools.partial(Handler, directory=ROOT)
)
print(f"http://localhost:{port}/editor/index.html", flush=True)
server.serve_forever()
