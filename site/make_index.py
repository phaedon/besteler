#!/usr/bin/env python3
"""Write the website: every PDF, plus index.html linking to them.

Usage: make_index.py OUTPUT_DIR MAKAM_TEXT SCORE.ly... SCORE.pdf... SCORE.preview.svg...

Bazel runs this; see defs.bzl.

Titles, composers and usuls come from each score's \\header block, with names
such as \\UssakTextLC looked up in the shared library.
"""
import html
import re
import shutil
import sys
from collections import Counter
from pathlib import Path
from urllib.parse import quote

OUT, MAKAM_TEXT, *FILES = map(Path, sys.argv[1:])

TEXTS = dict(
    re.findall(
        r'^(\w+)\s*=\s*"([^"]*)"',
        MAKAM_TEXT.read_text(encoding="utf-8"),
        re.M,
    )
)


def header_field(source, field, skip=()):
    """Return a header field, \\markup or a single name, as plain text."""
    match = re.search(rf"^\s*{field}\s*=\s*(?:\\markup\s*\{{(.*)\}}|(\\\w+))", source, re.M)
    if not match:
        return ""
    words = []
    for quoted, name, word in re.findall(r'"([^"]*)"|\\(\w+)|([^\s"\\]+)', match[1] or match[2]):
        if name in skip:
            continue
        if name and name not in TEXTS:
            sys.exit(f"{field}: \\{name} is not defined in makam-text.ily")
        words.append(TEXTS[name] if name else quoted or word)
    return " ".join(w for w in words if w)


def turkish_order(text):
    """Sort key for Turkish: ç after c, ı before i, and so on."""
    text = text.replace("I", "ı").replace("İ", "i").lower()
    text = text.translate(str.maketrans("âîû", "aiu"))
    return [ALPHABET.find(letter) for letter in text]


ALPHABET = " abcçdefgğhıijklmnoöpqrsştuüvwxyz"
FILTERS = {"makam": "Makam", "form": "Form", "usul": "Usul", "composer": "Composer"}


def read_score(score):
    source = score.read_text(encoding="utf-8")
    title = header_field(source, "titleLC") or score.stem
    form = header_field(source, "formLC")
    credit = header_field(source, "composername", skip=("MuzikText", "BesteCompText"))
    return {
        "letter": f"{score.parent.name}/{score.stem}.pdf",
        "a4": f"{score.parent.name}/{score.stem}-A4.pdf",
        "title": title,
        "makam": title.removesuffix(form).strip() if form else "",
        # A title says "Uşşak Peşrevi"; on its own the form is a "Peşrev".
        "form": "Peşrev" if form == "Peşrevi" else form,
        "usul": header_field(source, "usulname", skip=("UsuluText",)),
        "composer": re.sub(r"\s*\([^()]*\d[^()]*\)$", "", credit),
        "credit": credit,
        "subtitle": header_field(source, "subtitleText").strip("()"),
    }


def first_line(svg):
    """Return the image for use inside the page, so it takes the text colour."""
    svg = svg[svg.index("<svg") :]
    svg = re.sub(r"<style.*?</style>", "", svg, flags=re.S)
    return re.sub(r' width="[^"]*" height="[^"]*"', ' aria-hidden="true"', svg, count=1)


def entry(score):
    data = " ".join(f'data-{key}="{html.escape(score[key])}"' for key in FILTERS)
    details = [score["credit"], score["usul"], score["subtitle"]]
    details = " · ".join(html.escape(d) for d in details if d)
    return (
        f'<li {data}><a href="{quote(score["a4"])}">{html.escape(score["title"])}'
        f'<span class="line">{first_line(IMAGES[score["letter"]])}</span></a>'
        f'<small>{details}<br><a href="{quote(score["a4"])}">🌍 A4</a> · '
        # Windows shows the flag as "US", which still reads well.
        f'<a href="{quote(score["letter"])}">🇺🇸 Letter</a></small></li>'
    )


def menu(key, label):
    counts = Counter(score[key] for score in SCORES if score[key])
    options = "".join(
        f'<option value="{html.escape(value)}">{html.escape(value)} ({counts[value]})</option>'
        for value in sorted(counts, key=turkish_order)
    )
    return (
        f'<label>{label} <select name="{key}"><option value="">All</option>'
        f"{options}</select></label>"
    )


SCORES, IMAGES = [], {}
for file in FILES:
    path = f"{file.parent.name}/{file.name}"
    if file.suffix == ".ly":
        SCORES.append(read_score(file))
    elif file.suffix == ".svg":
        IMAGES[path.replace(".preview.svg", ".pdf")] = file.read_text(encoding="utf-8")
    else:
        (OUT / path).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(file, OUT / path)


def page_count(pdf):
    pages = len(re.findall(rb"/Type\s*/Page\b", (OUT / pdf).read_bytes()))
    return pages or sys.exit(f"{pdf}: can't count the pages")


# Catches a line or two spilling onto an extra page in only one of the sizes.
for score in SCORES:
    a4, letter = page_count(score["a4"]), page_count(score["letter"])
    if a4 != letter:
        sys.exit(f"{score['title']}: {a4} pages on A4 but {letter} on US Letter")

SCORES.sort(key=lambda s: (turkish_order(s["title"]), s["letter"]))

PAGE = """<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>besteler</title>
<style>
:root { color-scheme: light dark; }
body { font: 1.1rem/1.5 Georgia, "Times New Roman", serif; max-width: 46rem; margin: 3rem auto; padding: 0 1rem; }
h1 { font-weight: normal; }
form { display: flex; flex-wrap: wrap; gap: .75rem 1rem; margin: 2rem 0 1rem; }
label { font-size: .85rem; }
select { display: block; font: inherit; font-size: 1rem; max-width: 100%%; }
button { font: inherit; font-size: 1rem; align-self: end; }
ul { list-style: none; padding: 0; }
li { margin: 0 0 2rem; }
small { opacity: .75; }
[hidden] { display: none !important; }
.line { display: block; overflow-x: auto; margin: .5rem 0 .25rem; color: CanvasText; }
.line svg { display: block; width: 100%%; min-width: 34rem; }
.line text { font-family: Times, "Times New Roman", serif; white-space: pre; }
</style>
</head>
<body>
<h1>besteler</h1>
<p>Turkish classical / Ottoman music, engraved with
<a href="https://lilypond.org">LilyPond</a>.
<a href="https://github.com/phaedon/besteler">Source on GitHub</a>.</p>
<form hidden>
%(menus)s
<button type="reset">Show all</button>
</form>
<p id="none" role="status" hidden>No pieces match.</p>
<ul>
%(items)s
</ul>
<script>
// The choices are kept in the address, so a filtered list can be linked to.
const form = document.querySelector("form");
const menus = [...form.querySelectorAll("select")];
const items = [...document.querySelectorAll("li")];

function show() {
  let any = false;
  for (const item of items) {
    item.hidden = menus.some((m) => m.value && m.value !== item.dataset[m.name]);
    any ||= !item.hidden;
  }
  document.querySelector("#none").hidden = any;
  form.querySelector("button").hidden = menus.every((m) => !m.value);
}

function load() {
  const chosen = new URLSearchParams(location.search);
  for (const m of menus) {
    m.value = chosen.get(m.name) ?? "";
    if (m.selectedIndex < 0) m.value = "";
  }
  show();
}

function save() {
  const chosen = new URLSearchParams();
  for (const m of menus) if (m.value) chosen.set(m.name, m.value);
  history.replaceState(null, "", chosen.size ? "?" + chosen : location.pathname);
  show();
}

form.addEventListener("change", save);
form.addEventListener("reset", () => setTimeout(save));
addEventListener("pageshow", load);
form.hidden = false;
load();
</script>
</body>
</html>
"""

(OUT / "index.html").write_text(
    PAGE
    % {
        "menus": "\n".join(menu(key, label) for key, label in FILTERS.items()),
        "items": "\n".join(map(entry, SCORES)),
    },
    encoding="utf-8",
)
