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
import unicodedata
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


def plain(text):
    """Return text as it's written in a file name: "Tâhir Bûselik" is "tahir-buselik".

    Returns "" if there are letters with no obvious equivalent, such as Greek ones.
    """
    text = unicodedata.normalize("NFKD", text.replace("ı", "i"))
    text = "".join(c for c in text if not unicodedata.combining(c)).lower()
    if any(c.isalpha() and not c.isascii() for c in text):
        return ""
    return re.sub(r"[^a-z0-9]+", "-", re.sub("['’]", "", text)).strip("-")


# Forms that titles print with an ending: "Uşşak Peşrevi" is a "pesrev".
PLAIN_FORMS = {
    "ayin-i-serifi": "ayin-i-serif",
    "ciftetellisi": "ciftetelli",
    "pesrevi": "pesrev",
    "saz-semaisi": "saz-semai",
}


def name_error(path, score):
    """Return what's wrong if a file name doesn't match its score's header.

    Anything the header leaves out isn't checked. defs.bzl checks the format.
    """
    form = plain(score["form"])
    printed = {
        # Without the form at the end, the title isn't "makam form".
        "makam": plain(score["makam"]) if score["makam"] != score["title"] else "",
        "form": PLAIN_FORMS.get(form, form),
        "composer": plain(score["composer"]),
    }
    parts = path.stem.split("_")
    wrong = []
    for i, (field, expected) in enumerate(printed.items()):
        if expected and parts[i] != expected:
            wrong.append(f'the {field} is "{parts[i]}", but the score says "{score[field]}"')
            parts[i] = expected
    if not wrong:
        return ""
    return "\n  - ".join(
        [f"{path}", *wrong, f"rename it to {'_'.join(parts)}.ly, or correct the score's \\header"]
    )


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
        "a4": f"{score.parent.name}/{score.stem}_a4.pdf",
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
    a4, letter = quote(score["a4"]), quote(score["letter"])
    return (
        f'<li {data}><a class="score" href="{a4}">{html.escape(score["title"])}'
        f'<span class="line">{first_line(IMAGES[score["letter"]])}</span></a>'
        f'<div class="about"><span>{details}</span>'
        # Windows shows the flag as "US", which still reads well.
        f'<span class="sizes"><a href="{a4}">🌍 A4</a><a href="{letter}">🇺🇸 Letter</a></span>'
        "</div></li>"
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


SCORES, IMAGES, NAME_ERRORS = [], {}, []
for file in FILES:
    path = f"{file.parent.name}/{file.name}"
    if file.suffix == ".ly":
        SCORES.append(read_score(file))
        NAME_ERRORS.append(name_error(file, SCORES[-1]))
    elif file.suffix == ".svg":
        IMAGES[path.replace(".preview.svg", ".pdf")] = file.read_text(encoding="utf-8")
    else:
        (OUT / path).parent.mkdir(parents=True, exist_ok=True)
        shutil.copyfile(file, OUT / path)

if any(NAME_ERRORS):
    sys.exit(
        "\nThese file names don't match their scores:\n\n"
        + "\n\n".join(filter(None, NAME_ERRORS))
        + '\n\nSee "Naming a score" in README.md.\n'
    )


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
<title>Modal Music Treasury</title>
<meta name="description" content="Makam and related music from Turkey, Greece, the Balkans and their neighbours. Scores in A4 and US Letter.">
<style>
/* Colours and fonts shared with https://github.com/phaedon/smile-explorer */
:root {
  color-scheme: light;
  --surface: #fcfcfb;
  --surface-raised: #f4f3ef;
  --text-primary: #0b0b0b;
  --text-secondary: #52514e;
  --gridline: #e1e0d9;
  --control: #898781;
  --accent: #2a78d6;
  --font-prose: Charter, "Bitstream Charter", "Iowan Old Style", Georgia, serif;
  --font-ui: system-ui, -apple-system, "Segoe UI", sans-serif;
}
@media (prefers-color-scheme: dark) {
  :root {
    color-scheme: dark;
    --surface: #1a1a19;
    --surface-raised: #242422;
    --text-primary: #f0efec;
    --text-secondary: #c3c2b7;
    --gridline: #2c2c2a;
    --accent: #5598e7;
  }
}
* { box-sizing: border-box; }
[hidden] { display: none !important; }
body { margin: 0 auto; max-width: 792px; padding: 48px 16px 64px; background: var(--surface); color: var(--text-primary); font: 18px/1.6 var(--font-prose); -webkit-font-smoothing: antialiased; }
h1 { margin: 0 0 12px; font: 700 clamp(30px, 6vw, 42px)/1.2 var(--font-ui); letter-spacing: -.01em; }
p { margin: 0; color: var(--text-secondary); }
a { color: var(--accent); text-underline-offset: .2em; text-decoration-thickness: 1px; }
:focus-visible { outline: 2px solid var(--accent); outline-offset: 3px; border-radius: 4px; }

form { display: flex; flex-wrap: wrap; gap: 12px; margin: 32px 0 0; font: 14px/1.4 var(--font-ui); }
label { flex: 1 1 150px; min-width: 0; color: var(--text-secondary); }
select, button { height: 40px; padding: 0 10px; border: 1px solid var(--control); border-radius: 8px; background: var(--surface-raised); color: var(--text-primary); font: 16px var(--font-ui); }
select { display: block; width: 100%%; margin-top: 4px; }
button { align-self: end; cursor: pointer; }
#none { margin-top: 32px; }

ul { list-style: none; margin: 32px 0 0; padding: 0; }
li { padding: 24px 0; border-top: 1px solid var(--gridline); }
.score { color: inherit; font: 600 19px/1.3 var(--font-ui); letter-spacing: -.01em; text-decoration: none; }
.score:hover { color: var(--accent); }
.line { display: block; overflow-x: auto; margin: 10px 0 8px; color: var(--text-primary); }
.line svg { display: block; width: 100%%; min-width: 544px; }
.line text { font-weight: 400; letter-spacing: 0; font-family: Times, "Times New Roman", serif; white-space: pre; }
.about { display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 8px 16px; font: 15px/1.5 var(--font-ui); color: var(--text-secondary); }
.sizes { display: flex; gap: 8px; }
.sizes a { padding: 4px 12px; border: 1px solid var(--gridline); border-radius: 8px; background: var(--surface-raised); color: var(--text-primary); font-size: 14px; text-decoration: none; white-space: nowrap; }
.sizes a:hover, button:hover, select:hover { border-color: var(--accent); }
</style>
</head>
<body>
<h1>Modal Music Treasury</h1>
<p>Makam and related music from Turkey, Greece, the Balkans and their neighbours, engraved with
<a href="https://lilypond.org">LilyPond</a>.
<a href="https://github.com/phaedon/modal-music-treasury">Source on GitHub</a>.</p>
<p>Many of these scores, and the notation library behind them, are the work of
<a href="https://github.com/phaedon/modal-music-treasury#adam-good">Adam Good</a>.</p>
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
