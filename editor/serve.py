#!/usr/bin/env python3
"""Serves the editor to this computer only.

The scores and the library come from GitHub, from main or from the branch of a pull request,
and not from the files that are checked out. Corrections go to GitHub with the login of the gh
command.
"""

import base64
import datetime
import functools
import http.server
import io
import json
import pathlib
import re
import subprocess
import sys
import tarfile
import urllib.parse

ROOT = pathlib.Path(__file__).resolve().parent.parent
REPOSITORY = "phaedon/modal-music-treasury"
BRANCH = "main"
LARGEST_REQUEST = 1_000_000


def names(files):
    """The names that scores print, such as \\UssakTextLC."""
    text = files["lib/makam-names.ily"] + files["lib/makam-text.ily"]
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


def scores(files):
    """Every score, for the menu."""
    texts = names(files)
    result = []
    for name, source in sorted(files.items()):
        path = pathlib.PurePath(name)
        if path.parts[0] != "scores" or path.suffix != ".ly":
            continue
        title, subtitle, composer = (
            header_field(source, field, texts)
            for field in ("titleLC", "subtitleText", "composername")
        )
        result.append(
            {
                "path": path.relative_to("scores").as_posix(),
                "title": title or path.stem,
                "subtitle": subtitle.strip("()"),
                "composer": re.sub(r"\s*\([^()]*\d[^()]*\)$", "", composer),
            }
        )
    return result


class Problem(Exception):
    """Why something can't be done, for the person who asked for it."""


def git(*arguments):
    result = subprocess.run(["git", *arguments], cwd=ROOT, capture_output=True, timeout=60)
    if result.returncode:
        raise Problem(f"git refused: {result.stderr.decode(errors='replace').strip()}")
    return result.stdout


@functools.lru_cache(maxsize=8)
def files_at(commit):
    """The text of every file in lib/ and scores/ in a commit."""
    with tarfile.open(fileobj=io.BytesIO(git("archive", commit, "lib", "scores"))) as archive:
        return {
            member.name: archive.extractfile(member).read().decode()
            for member in archive
            if member.isfile() and member.name.endswith((".ly", ".ily"))
        }


def latest(branch):
    """Download a branch, without changing the files that are checked out. Return its commit."""
    if not re.fullmatch(r"\w[\w./-]*", branch, re.ASCII) or ".." in branch:
        raise Problem("That isn’t the name of a branch.")
    tracking = f"refs/remotes/origin/{branch}"
    git("fetch", "--quiet", "--no-tags", "origin", f"+refs/heads/{branch}:{tracking}")
    return git("rev-parse", tracking).decode().strip()


def pull_requests():
    """The open pull requests with scores, except those from forks: they aren't ours to change."""
    pulls = gh(
        *("pr", "list", "--repo", REPOSITORY, "--state", "open", "--limit", "100"),
        *("--json", "number,title,url,headRefName,isCrossRepository,files"),
    )
    result = []
    for pull in pulls:
        changed = [
            file["path"].removeprefix("scores/")
            for file in pull["files"]
            if re.fullmatch(r"scores/.*\.ly", file["path"])
        ]
        if changed and not pull["isCrossRepository"]:
            fields = {key: pull[key] for key in ("number", "title", "url")}
            result.append({**fields, "branch": pull["headRefName"], "changed": changed})
    return result


def gh(*arguments, body=None):
    """Run gh as the person who is signed in to it, and return the JSON it prints."""
    try:
        result = subprocess.run(
            ["gh", *arguments], input=body, capture_output=True, text=True, timeout=30
        )
    except FileNotFoundError:
        raise Problem("Install GitHub’s gh command, then run “gh auth login”.") from None
    except subprocess.TimeoutExpired:
        raise Problem("GitHub didn’t answer in time.") from None
    if result.returncode:
        raise Problem(f"GitHub refused: {result.stderr.strip()}")
    return json.loads(result.stdout) if result.stdout.strip() else None


def github(method, path, **fields):
    """Call GitHub's API."""
    command = ["api", "--method", method, f"repos/{REPOSITORY}/{path}"]
    if fields:
        return gh(*command, "--input", "-", body=json.dumps(fields))
    return gh(*command)


def published_score(branch, file, before, after):
    """Compare a score with the one on GitHub, and return GitHub's name for that version."""
    query = urllib.parse.urlencode({"ref": branch})
    published = github("GET", f"contents/{file}?{query}")
    text = base64.b64decode(published["content"]).decode()
    if text == after:
        raise Problem("GitHub already has this version of the score.")
    if text != before:
        raise Problem(
            "This score has changed on GitHub since you opened it. Reload the page to get the "
            "latest version, so that your correction doesn’t undo someone else’s."
        )
    return published["sha"]


def commit_score(branch, file, sha, text, message):
    """Commit a score. GitHub refuses if the file isn't the version that was compared."""
    content = base64.b64encode(text.encode()).decode()
    github("PUT", f"contents/{file}", message=message, content=content, sha=sha, branch=branch)


def propose(branch, path, before, after, title, description):
    """Send a correction to GitHub, and return the address of its pull request.

    A score from main goes on a new branch with a pull request of its own. One from a pull
    request is committed to that pull request.
    """
    if not re.fullmatch(r"[a-z0-9-]+/[a-z0-9_-]+\.ly", path):
        raise Problem("That isn’t the path of a score.")
    if not title or "\n" in title:
        raise Problem("The correction needs a title of one line.")
    file = f"scores/{path}"
    if branch != BRANCH:
        pull = next((p for p in pull_requests() if p["branch"] == branch), None)
        if not pull:
            raise Problem("That pull request isn’t open any more.")
        sha = published_score(branch, file, before, after)
        commit_score(branch, file, sha, after, f"{title}\n\n{description}".strip())
        return pull["url"]

    sha = published_score(BRANCH, file, before, after)
    start = github("GET", f"git/ref/heads/{BRANCH}")["object"]["sha"]
    now = datetime.datetime.now().strftime("%Y%m%d-%H%M%S")
    correction = f"correct-{pathlib.PurePath(path).stem}-{now}"
    github("POST", "git/refs", ref=f"refs/heads/{correction}", sha=start)
    try:
        commit_score(correction, file, sha, after, title)
        pull = github("POST", "pulls", title=title, body=description, head=correction, base=BRANCH)
    except Problem:
        github("DELETE", f"git/refs/heads/{correction}")
        raise
    return pull["html_url"]


class Handler(http.server.SimpleHTTPRequestHandler):
    extensions_map = {
        **http.server.SimpleHTTPRequestHandler.extensions_map,
        ".mjs": "text/javascript",
        ".wasm": "application/wasm",
        ".ily": "text/plain; charset=utf-8",
    }

    def do_GET(self):
        address = urllib.parse.urlsplit(self.path)
        file = re.fullmatch(r"/editor/at/([0-9a-f]{40})/(.+)", address.path)
        try:
            if address.path == "/editor/versions.json":
                self.send_json(200, [{"branch": BRANCH, "changed": []}, *pull_requests()])
            elif address.path == "/editor/scores.json":
                branch = urllib.parse.parse_qs(address.query).get("branch", [BRANCH])[0]
                commit = latest(branch)
                self.send_json(200, {"commit": commit, "scores": scores(files_at(commit))})
            elif file:
                text = files_at(file[1]).get(urllib.parse.unquote(file[2]))
                if text is None:
                    self.send_json(404, {"problem": "There is no such file."})
                else:
                    self.send_body(200, "text/plain; charset=utf-8", text.encode())
            else:
                super().do_GET()
        except Problem as problem:
            self.send_json(502, {"problem": str(problem)})

    def do_POST(self):
        # Only the editor's own page may ask, and not another website that is open.
        host = self.headers.get("Host")
        port = self.server.server_port
        if (
            self.path != "/editor/correction"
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
            names = ("branch", "path", "before", "after", "title", "description")
            fields = [request[name] for name in names]
            if not all(isinstance(field, str) for field in fields):
                raise ValueError
        except (ValueError, KeyError, TypeError):
            self.send_json(400, {"problem": "The request can’t be read."})
            return
        try:
            self.send_json(200, {"url": propose(*fields)})
        except Problem as problem:
            self.send_json(502, {"problem": str(problem)})

    def send_json(self, status, value):
        body = json.dumps(value, ensure_ascii=False).encode()
        self.send_body(status, "application/json; charset=utf-8", body)

    def send_body(self, status, kind, body):
        self.send_response(status)
        self.send_header("Content-Type", kind)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def translate_path(self, path):
        resolved = pathlib.Path(super().translate_path(path)).resolve()
        allowed = resolved.is_relative_to(ROOT / "editor")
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
