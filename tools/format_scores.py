#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = ["python-ly==0.9.10"]
# ///
"""Tidy the layout of the scores: indentation, braces and trailing spaces.

Usage: format_scores.py [--check] [SCORE.ly...]

Formats every score if none are named. With --check, changes nothing and only
lists the scores that need it, as warnings on the pull request in GitHub Actions.

This is the formatter from Frescobaldi. It only changes spaces and line breaks.
"""
import argparse
import os
from itertools import zip_longest
from pathlib import Path

import ly.document
import ly.indent
import ly.reformat

ROOT = Path(__file__).resolve().parent.parent


def formatted(source):
    document = ly.document.Document(source, "lilypond")
    indenter = ly.indent.Indenter()
    indenter.indent_width = 2
    ly.reformat.reformat(ly.document.Cursor(document), indenter)
    return document.plaintext()


parser = argparse.ArgumentParser(description="Tidy the layout of the scores.")
parser.add_argument("--check", action="store_true", help="only list the scores that need it")
parser.add_argument("scores", nargs="*", type=Path, help="default: every score")
args = parser.parse_args()

for path in args.scores or sorted(ROOT.glob("scores/*/*.ly")):
    old = path.read_text(encoding="utf-8")
    new = formatted(old)
    if new == old:
        continue
    name = os.path.relpath(path, ROOT)
    if not args.check:
        path.write_text(new, encoding="utf-8")
        print(f"Formatted {name}")
        continue
    pairs = zip_longest(old.split("\n"), new.split("\n"))
    line = next(n for n, (a, b) in enumerate(pairs, 1) if a != b)
    message = f"The layout could be tidier, starting here. To fix it, run: tools/format_scores.py {name}"
    if os.environ.get("GITHUB_ACTIONS"):
        print(f"::warning file={name},line={line},title=Formatting::{message}")
    else:
        print(f"{name}:{line}: {message}")
