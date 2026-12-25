#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# ///
"""Turn lib/names.toml into lib/makam-names.ily, which the scores use.

Usage: make_names.py [--check]

Bazel runs it before each build; see tools/bazel. Without Bazel, run it after changing
names.toml. Commit both files. With --check, changes nothing
and fails if makam-names.ily is out of date.
"""
import argparse
import sys
import tomllib
import unicodedata
from pathlib import Path

LIB = Path(__file__).resolve().parent.parent / "lib"
SOURCE = LIB / "names.toml"
OUTPUT = LIB / "makam-names.ily"

HEADER = r"""%% Names with their Turkish letters, for titles and headings.
%%
%% Don't edit this file. Change names.toml, then run tools/make_names.py.

\version "2.26.0"
"""
# The heading of each section of names.toml, and the fields that a name can have there.
SECTIONS = {
    "makams": (r"Makams: \XText in capitals, \XTextLC in lower case", {"name", "capitals"}),
    "forms": (r"Forms: \XText in capitals, \XTextLC in lower case", {"name", "capitals"}),
    "usuls": (r"Usuls: \XText", {"name"}),
    "people": (
        r"Composers and poets: \X and, for their years, \XDATE",
        {"name", "born", "died", "living", "dates"},
    ),
}


def capitals(text):
    """Return text in Turkish capitals: i becomes İ, and ı becomes I."""
    return text.replace("i", "İ").replace("ı", "I").upper()


def years(person):
    """Return a person's years in brackets, with ?? for those that aren't known."""
    if "dates" in person:
        return f"({person['dates']})" if person["dates"] else ""
    died = person.get("died", "" if person.get("living") else "??")
    return f"({person.get('born', '??')}–{died})"


def commands(section, key, entry):
    """Return the LilyPond commands for a name, with their texts."""
    name = entry["name"]
    if section == "people":
        return {key: name, key + "DATE": years(entry)}
    if section == "usuls":
        return {key + "Text": name}
    return {key + "Text": entry.get("capitals", capitals(name)), key + "TextLC": name}


def problem(section, entry):
    """Return what's wrong with a name, if anything."""
    fields = SECTIONS[section][1]
    if not isinstance(entry.get("name"), str) or not entry["name"]:
        return "it needs a name"
    if unknown := sorted(set(entry) - fields):
        return f"unknown field: {', '.join(unknown)}"
    if "dates" in entry and entry.keys() & {"born", "died", "living"}:
        return "use either dates, or born and died"
    if "living" in entry and (entry["living"] is not True or "died" in entry):
        return "living can only be true, and only without died"
    for value in map(str, entry.values()):
        if '"' in value or "\\" in value or "\n" in value:
            return "quotation marks, backslashes and line breaks aren't allowed"
        if value != unicodedata.normalize("NFC", value):
            return f'"{value}" has a letter with a separate accent: type it as one letter'
    return ""


def generate(names):
    errors = [f"unknown section: {s}" for s in names if s not in SECTIONS]
    defined = set()
    blocks = [HEADER]
    for section, (heading, _) in SECTIONS.items():
        lines = [f"%%%%%%%%%% {heading}\n"]
        previous = ""
        for key, entry in names.get(section, {}).items():
            if isinstance(entry, str):
                entry = {"name": entry}
            if not (key.isascii() and key.isalpha()):
                errors.append(f"{section}: {key}: only the letters a-z and A-Z work in a command")
            if key.lower() < previous.lower():
                errors.append(f"{section}: {key} belongs before {previous}")
            previous = key
            if error := problem(section, entry):
                errors.append(f"{section}: {key}: {error}")
                continue
            for command, text in commands(section, key, entry).items():
                if command in defined:
                    errors.append(f"{section}: {key}: \\{command} is defined twice")
                defined.add(command)
                lines.append(f'{command} = "{text}"')
        blocks.append("\n".join(lines) + "\n")
    if errors:
        sys.exit("lib/names.toml:\n  - " + "\n  - ".join(errors))
    return "\n".join(blocks)


parser = argparse.ArgumentParser(description="Turn lib/names.toml into lib/makam-names.ily.")
parser.add_argument("--check", action="store_true", help="only fail if it's out of date")
args = parser.parse_args()

try:
    names = tomllib.loads(SOURCE.read_text(encoding="utf-8"))
except tomllib.TOMLDecodeError as error:
    sys.exit(f"lib/names.toml: {error}")
new = generate(names)
if not OUTPUT.exists() or OUTPUT.read_text(encoding="utf-8") != new:
    if args.check:
        sys.exit("lib/makam-names.ily doesn't match lib/names.toml. Run: tools/make_names.py")
    OUTPUT.write_text(new, encoding="utf-8")
    print("Wrote lib/makam-names.ily")
