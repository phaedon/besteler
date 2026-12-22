#!/usr/bin/env python3
"""Write build/index.html, a page linking to every engraved score.

Titles, composers and usuls come from each score's \\header block, with names
such as \\UssakTextLC looked up in the shared library.
"""
import html
import re
import sys
from pathlib import Path
from urllib.parse import quote

ROOT = Path(__file__).resolve().parent.parent
PIECES = ROOT / "bbb-pieces"
BUILD = ROOT / "build"
SECTIONS = {"aaa-instrumental": "Instrumental", "bbb-vocal": "Vocal"}

TEXTS = dict(
    re.findall(
        r'^(\w+)\s*=\s*"([^"]*)"',
        (ROOT / "aaa-makam-inits" / "makam-text.ly").read_text(encoding="utf-8"),
        re.M,
    )
)


def header_field(source, field, skip=()):
    """Return a \\markup header field as plain text."""
    match = re.search(rf"^\s*{field}\s*=\s*\\markup\s*\{{(.*)\}}", source, re.M)
    if not match:
        return ""
    words = []
    for quoted, name, word in re.findall(r'"([^"]*)"|\\(\w+)|([^\s"\\]+)', match[1]):
        if name in skip:
            continue
        if name and name not in TEXTS:
            sys.exit(f"{field}: \\{name} is not defined in makam-text.ly")
        words.append(TEXTS[name] if name else quoted or word)
    return " ".join(w for w in words if w)


def entry(score):
    source = score.read_text(encoding="utf-8")
    pdf = score.relative_to(PIECES).with_suffix(".pdf")
    if not (BUILD / pdf).exists():
        sys.exit(f"build/{pdf} is missing: run make first")
    title = header_field(source, "titleLC") or score.stem
    details = [
        header_field(source, "composername", skip=("MuzikText", "BesteCompText")),
        header_field(source, "usulname", skip=("UsuluText",)),
        header_field(source, "subtitleText").strip("()"),
    ]
    details = " · ".join(html.escape(d) for d in details if d)
    link = f'<a href="{quote(pdf.as_posix())}">{html.escape(title)}</a>'
    return title, f"<li>{link}<br><small>{details}</small></li>"


body = []
for folder in sorted(p for p in PIECES.iterdir() if p.is_dir()):
    items = sorted(entry(score) for score in folder.glob("*.ly"))
    if items:
        body.append(f"<h2>{html.escape(SECTIONS.get(folder.name, folder.name))}</h2>")
        body.append("<ul>\n" + "\n".join(item for _, item in items) + "\n</ul>")

(BUILD / "index.html").write_text(
    """<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>besteler</title>
<style>
:root { color-scheme: light dark; }
body { font: 1.1rem/1.5 Georgia, "Times New Roman", serif; max-width: 38rem; margin: 3rem auto; padding: 0 1rem; }
h1, h2 { font-weight: normal; }
ul { list-style: none; padding: 0; }
li { margin: 0 0 1rem; }
small { opacity: .75; }
</style>
</head>
<body>
<h1>besteler</h1>
<p>Turkish classical / Ottoman music, engraved with
<a href="https://lilypond.org">LilyPond</a>.
<a href="https://github.com/phaedon/besteler">Source on GitHub</a>.</p>
"""
    + "\n".join(body)
    + "\n</body>\n</html>\n",
    encoding="utf-8",
)
