#!/usr/bin/env python3
"""Write the editor for the website: the page, LilyPond, and a copy of the scores and library.

Usage: make_site.py OUTPUT_DIR PATH=FILE...

PATH is where the file goes, or scores/... or lib/... for the scores and the library. Bazel runs
this; see site/defs.bzl. On the website the page reads the same addresses as from serve.py, but
they are files, and only main is there.
"""

import hashlib
import json
import shutil
import sys
from pathlib import Path

from scores import scores

# Signs readers in and sends their corrections. See worker/README.md.
SERVICE = "https://treasury-editor.phaedonsinis.workers.dev"

OUT = Path(sys.argv[1])
FILES = dict(argument.split("=", 1) for argument in sys.argv[2:])

texts = {}
for name, file in sorted(FILES.items()):
    if name.startswith(("scores/", "lib/")):
        texts[name] = Path(file).read_text(encoding="utf-8")
    else:
        (OUT / name).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(file, OUT / name)

# A new address for each version, so that a browser never mixes old files with new ones.
version = hashlib.sha256(json.dumps(texts).encode()).hexdigest()[:16]
for name, text in texts.items():
    target = OUT / "at" / version / name
    target.parent.mkdir(parents=True, exist_ok=True)
    target.write_text(text, encoding="utf-8")


def write_json(name, value):
    (OUT / name).write_text(json.dumps(value, ensure_ascii=False), encoding="utf-8")


write_json("versions.json", [{"branch": "main", "changed": [], "service": SERVICE}])
write_json("scores.json", {"commit": version, "scores": scores(texts)})
