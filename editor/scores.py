"""Reads the names of the scores, for the menu."""

import pathlib
import re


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
