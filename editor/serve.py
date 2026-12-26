#!/usr/bin/env python3
"""Serves the editor, the library and the scores to this computer only.

It also makes pull requests, with the GitHub login of the gh command.
"""

import base64
import datetime
import functools
import http.server
import json
import pathlib
import re
import subprocess
import sys

ROOT = pathlib.Path(__file__).resolve().parent.parent
ALLOWED = ("/editor/", "/lib/", "/scores/")
REPOSITORY = "phaedon/modal-music-treasury"
BRANCH = "main"
LARGEST_REQUEST = 1_000_000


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


class Problem(Exception):
    """Why there is no pull request, for the person who asked for it."""


def github(method, path, **fields):
    """Call GitHub's API as the person who is signed in to gh."""
    command = ["gh", "api", "--method", method, f"repos/{REPOSITORY}/{path}"]
    if fields:
        command += ["--input", "-"]
    try:
        result = subprocess.run(
            command, input=json.dumps(fields), capture_output=True, text=True, timeout=30
        )
    except FileNotFoundError:
        raise Problem("Install GitHub’s gh command, then run “gh auth login”.") from None
    except subprocess.TimeoutExpired:
        raise Problem("GitHub didn’t answer in time.") from None
    if result.returncode:
        raise Problem(f"GitHub refused: {result.stderr.strip()}")
    return json.loads(result.stdout) if result.stdout.strip() else None


def create_pull_request(path, before, after, title, description):
    """Put a changed score on a new branch, open a pull request, and return its address."""
    if not re.fullmatch(r"[a-z0-9-]+/[a-z0-9_-]+\.ly", path):
        raise Problem("That isn’t the path of a score.")
    if not title or "\n" in title:
        raise Problem("The pull request needs a title of one line.")
    file = f"scores/{path}"
    published = github("GET", f"contents/{file}?ref={BRANCH}")
    text = base64.b64decode(published["content"]).decode()
    if text == after:
        raise Problem("GitHub already has this version of the score.")
    if text != before:
        raise Problem(
            "This score is different on GitHub. Get the latest version first, so that your "
            "correction doesn’t undo someone else’s."
        )
    start = github("GET", f"git/ref/heads/{BRANCH}")["object"]["sha"]
    now = datetime.datetime.now().strftime("%Y%m%d-%H%M%S")
    branch = f"correct-{pathlib.PurePath(path).stem}-{now}"
    github("POST", "git/refs", ref=f"refs/heads/{branch}", sha=start)
    try:
        # GitHub refuses this if the file isn't the one that was compared.
        github(
            "PUT",
            f"contents/{file}",
            message=title,
            content=base64.b64encode(after.encode()).decode(),
            sha=published["sha"],
            branch=branch,
        )
        pull = github("POST", "pulls", title=title, body=description, head=branch, base=BRANCH)
    except Problem:
        github("DELETE", f"git/refs/heads/{branch}")
        raise
    return pull["html_url"]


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
        self.send_json(200, scores())

    def do_POST(self):
        # Only the editor's own page may ask, and not another website that is open.
        host = self.headers.get("Host")
        port = self.server.server_port
        if (
            self.path != "/editor/pull-request"
            or host not in (f"localhost:{port}", f"127.0.0.1:{port}")
            or self.headers.get("Origin") != f"http://{host}"
            or self.headers.get("Content-Type") != "application/json"
        ):
            self.send_json(403, {"problem": "Only the editor can do this."})
            return
        try:
            length = int(self.headers.get("Content-Length", 0))
            if not 0 < length <= LARGEST_REQUEST:
                raise ValueError
            request = json.loads(self.rfile.read(length))
            fields = [request[k] for k in ("path", "before", "after", "title", "description")]
            if not all(isinstance(field, str) for field in fields):
                raise ValueError
        except (ValueError, KeyError, TypeError):
            self.send_json(400, {"problem": "The request can’t be read."})
            return
        try:
            self.send_json(200, {"url": create_pull_request(*fields)})
        except Problem as problem:
            self.send_json(502, {"problem": str(problem)})

    def send_json(self, status, value):
        body = json.dumps(value, ensure_ascii=False).encode()
        self.send_response(status)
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
