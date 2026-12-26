#!/usr/bin/env python3
"""Serves the editor, the library and the scores to this computer only."""

import functools
import http.server
import json
import pathlib
import re
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
ALLOWED = ("/editor/", "/lib/", "/scores/")


def names():
    """The names that scores print, such as \\UssakTextLC."""
    files = [ROOT / "lib/makam-names.ily", ROOT / "lib/makam-text.ily"]
    text = "".join(file.read_text(encoding="utf-8") for file in files)
    return dict(re.findall(r'^(\w+)\s*=\s*"([^"]*)"', text, re.M))


def header_field(source, field, texts):
    """A header field as plain text, much as site/make_index.py reads it."""
    match = re.search(
        rf'^\s*{field}\s*=\s*(?:\\markup\s*\{{(.*)\}}|(\\\w+|"[^"]*"))', source, re.M
    )
    if not match:
        return ""
    words = [
        texts.get(name, "") if name else quoted or word
        for quoted, name, word in re.findall(
            r'"([^"]*)"|\\(\w+)|([^\s"\\]+)', match[1] or match[2]
        )
        if name not in ("MuzikText", "BesteCompText")
    ]
    return " ".join(filter(None, words))


def scores():
    """Every score, for the menu."""
    texts = names()
    result = []
    for file in sorted((ROOT / "scores").rglob("*.ly")):
        source = file.read_text(encoding="utf-8")
        title, subtitle, composer = (
            header_field(source, field, texts)
            for field in ("titleLC", "subtitleText", "composername")
        )
        result.append(
            {
                "path": file.relative_to(ROOT / "scores").as_posix(),
                "title": title or file.stem,
                "subtitle": subtitle.strip("()"),
                "composer": re.sub(r"\s*\([^()]*\d[^()]*\)$", "", composer),
            }
        )
    return result


class Handler(http.server.SimpleHTTPRequestHandler):
    extensions_map = {
        **http.server.SimpleHTTPRequestHandler.extensions_map,
        ".mjs": "text/javascript",
        ".wasm": "application/wasm",
        ".ly": "text/plain; charset=utf-8",
        ".ily": "text/plain; charset=utf-8",
    }

    def do_GET(self):
        if self.path != "/editor/scores.json":
            super().do_GET()
            return
        body = json.dumps(scores(), ensure_ascii=False).encode()
        self.send_response(200)
        self.send_header("Content-Type", "application/json; charset=utf-8")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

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
