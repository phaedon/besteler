#!/usr/bin/env python3
"""Read the usul patterns in the shared library, for the website's usul page.

Usage: usuls.py USUL_NOTATION OUTPUT_DIR

Writes a LilyPond file for each pattern in USULS. Bazel engraves them, and
make_index.py puts the results in the page; see defs.bzl.
"""
import json
import re
import sys
from fractions import Fraction
from pathlib import Path

# name:     in names.toml, which is also how scores name their usul
# time:     the time signature
# groups:   how the cycle divides, in beats, with ; between the usuls of a longer one
# patterns: in usul-notation.ily, with what to call them on the page
# Shortest first.
USULS = [
    ("NimSofyan", "2/4", "2", {"Basic": "NimSofyanPattern"}),
    ("Semai", "3/4", "3", {"Basic": "SemaiPattern"}),
    ("Sofyan", "4/4", "4", {"Basic": "SofyanPattern", "Velvele": "SofyanVelvele"}),
    ("TurkAksagi", "5/8", "2+3", {"Basic": "TurkAksagiPattern", "Velvele": "TurkAksagiVelvele"}),
    ("YurukSemai", "6/8", "3+3", {"Basic": "YurukSemaiPattern", "Velvele": "YurukSemaiVelvele"}),
    ("SenginSemai", "6/4", "3+3", {"Basic": "SenginSemaiPattern"}),
    ("DevriHindi", "7/8", "3+2+2", {"Basic": "DevriHindiPattern", "Velvele 1": "DevriHindiVelvele", "Velvele 2": "DevriHindiVelveleTwo"}),
    ("DevriTuran", "7/8", "2+2+3", {"Basic": "DevriTuranPattern", "Velvele": "DevriTuranVelvele"}),
    ("Duyek", "8/8", "4+4", {"Basic": "DuyekPattern", "Velvele": "DuyekVelvele"}),
    ("AgirDuyek", "8/4", "4+4", {"Basic": "AgirDuyekPattern", "Velvele": "AgirDuyekVelvele"}),
    ("Musemmen", "8/8", "3+2+3", {"Basic": "MusemmenPattern", "Velvele": "MusemmenVelvele"}),
    ("Aksak", "9/8", "2+2+2+3", {"Basic": "AksakPattern", "Velvele": "AksakVelvele"}),
    ("AgirAksak", "9/4", "2+2+2+3", {"Basic 1": "AgirAksakPattern", "Basic 2": "AgirAksakPatternTwo", "Velvele": "AgirAksakVelvele"}),
    ("Evfer", "9/8", "2+2+2+3", {"Basic": "EvferPattern", "Velvele": "EvferVelvele"}),
    ("RaksAksagi", "9/8", "2+3+2+2", {"Basic": "RaksAksagiPattern", "Velvele": "RaksAksagiVelvele"}),
    ("CifteSofyan", "9/8", "2+2+2+3", {"Basic": "CifteSofyanPattern", "Velvele": "CifteSofyanVelvele"}),
    ("AksakSemai", "10/8", "3+2+2+3", {"Basic": "AksakSemaiPattern", "Velvele": "AksakSemaiVelvele"}),
    ("Curcuna", "10/8", "3+2+2+3", {"Basic": "CurcunaPattern"}),
    ("AgirAksakSemai", "10/4", "3+2+2+3", {"Basic": "AgirAksakSemaiPattern"}),
    ("CengiHarbi", "10/8", "2+2+3+3", {"Basic": "CengiHarbiPattern"}),
    ("LenkFahte", "10/4", "6+4", {"Basic": "LenkFahtePattern"}),
    ("TekVurus", "11/8", "5+6", {"Basic": "TekVurusPattern"}),
    ("Firenkcin", "12/8", "3+3+2+2+2", {"Basic": "FirenkcinPattern"}),
    ("IkizAksak", "12/8", "3+4+5", {"Basic": "IkizAksakPattern"}),
    ("NimCenber", "12/8", "4+6+2", {"Basic": "NimCenberPattern"}),
    ("NimEvsat", "13/8", "5+4+4", {"Basic": "NimEvsatPattern"}),
    ("SarkiDevriRevani", "13/8", "3+4+4+2", {"Basic": "SarkiDevriRevaniPattern"}),
    ("BektasiDevriRevani", "13/8", "4+5+4", {"Basic": "BektasiDevriRevaniPattern"}),
    ("AyinDevriRevani", "14/8", "3+4+3+4", {"Basic": "AyinDevriRevaniPattern", "Velvele": "AyinDevriRevaniVelvele"}),
    ("Raksan", "15/8", "3+5+4+3", {"Basic": "RaksanPattern"}),
    ("CifteDuyek", "16/4", "4+4+4+4", {"Basic": "CifteDuyekPattern", "Velvele": "CifteDuyekVelvele"}),
    ("Fahte", "20/4", "4+6+6+4", {"Basic": "FahtePattern", "Velvele 1": "FahteVelvele", "Velvele 2": "FahteVelveleTwo"}),
    ("Cenber", "24/4", "4+4+6+6+4", {"Basic": "CenberPattern", "Velvele 1": "CenberVelvele", "Velvele 2": "CenberVelveleTwo", "Velvele 3": "CenberVelveleThree"}),
    ("AgirCenber", "24/2", "4+4+6+6+4", {"Velvele": "AgirCenberVelvele"}),
    ("DevriKebir", "28/4", "6+4+4+6+4+4", {"Basic 1": "DevriKebirPattern", "Basic 2": "DevriKebirPatternTwo", "Velvele 1": "DevriKebirVelvele", "Velvele 2": "DevriKebirVelveleTwo", "Velvele 3": "DevriKebirVelveleThree"}),
    ("Hafif", "32/4", "4+4+4+4+4+4+4+4", {"Basic 1": "HafifPattern", "Basic 2": "HafifPatternTwo", "Velvele": "HafifVelvele"}),
    ("Muhammes", "32/4", "4+4+4+4+4+4+4+4", {"Basic": "MuhammesPattern", "Velvele": "MuhammesVelvele"}),
    ("Berefsan", "32/4", "6+6+4+4+4+4+4", {"Basic": "BerefsanPattern", "Velvele": "BerefsanVelvele"}),
    ("Sakil", "48/4", "4+6+4+6+6+6+4+4+4+4", {"Basic": "SakilPattern"}),
    ("AgirSakil", "48/2", "4+6+4+6+6+6+4+4+4+4", {"Basic": "AgirSakilPattern"}),
    ("MuzaafDevriKebir", "56/4", "6+4+4+6+4+4; 6+4+4+6+4+4", {"Velvele 1": "MuzaafDevriKebirVelvele", "Velvele 2": "MuzaafDevriKebirVelveleTwo"}),
    ("Havi", "64/4", "4+4+6+6+4+4+4+4+4+4+4+4+4+4+4", {"Basic": "HaviPattern"}),
    ("Zencir", "120/4", "4+4+4+4; 4+6+6+4; 4+4+6+6+4; 6+4+4+6+4+4; 6+6+4+4+4+4+4", {"Velvele": "ZencirVelvele"}),
]  # fmt: skip

# More than this and the engraving gets crowded.
MOST_STROKES_PER_LINE = 21


class Library:
    """The patterns in usul-notation.ily."""

    TOKEN = re.compile(
        r"""\s*(?:
          (?P<skip>\\drummode\b|[{}])
        | \\(?P<name>\w+)
        | (?P<note>kdl|kdh|<\s*kd[lh]\s+kd[lh]\s*>)(?P<length>\d+\.?)?[_^]\\(?P<syllable>[A-Z]+)
        )""",
        re.X,
    )

    def __init__(self, path):
        text = path.read_text(encoding="utf-8")
        self.text = re.sub(r"%.*", "", text)
        self.syllables = dict(re.findall(r'^([A-Z]+) = \\syllable "([^"]+)"', self.text, re.M))

    def block(self, name):
        match = re.search(rf"^{name} = (?:\\drummode )?\{{(.*?)^\}}", self.text, re.M | re.S)
        return match[1] if match else sys.exit(f"{name} isn't in usul-notation.ily")

    def strokes(self, name):
        """Return (length in whole notes, syllable, "dum", "tek" or "both") for each stroke."""
        found = []
        self._read(name, self.block(name), found)
        return found

    def _read(self, name, text, found):
        at, length = 0, None
        text = text.rstrip()
        while at < len(text):
            token = self.TOKEN.match(text, at)
            if not token:
                sys.exit(f"{name}: can't read {text[at:at + 40].strip()!r}")
            at = token.end()
            if token["name"]:
                self._read(token["name"], self.block(token["name"]), found)
            elif token["note"]:
                length = token["length"] or length
                whole = Fraction(1, int(length.rstrip("."))) * (Fraction(3, 2) if length.endswith(".") else 1)
                drum = "both" if "<" in token["note"] else {"kdl": "dum", "kdh": "tek"}[token["note"]]
                found.append((whole, self.syllables[token["syllable"]], drum))


def read(path):
    """Return the usuls, with each pattern's strokes measured in beats."""
    library, usuls = Library(path), []
    for name, time, groups, patterns in USULS:
        beats, unit = map(int, time.split("/"))
        sections = [[int(g) for g in s.split("+")] for s in groups.split(";")]
        if sum(map(sum, sections)) != beats:
            sys.exit(f"{name}: {groups} doesn't add up to {beats}")
        found = []
        for label, variable in patterns.items():
            strokes = [(length * unit, *rest) for length, *rest in library.strokes(variable)]
            total = sum(s[0] for s in strokes)
            if total != beats:
                sys.exit(f"{variable} lasts {total} beats, but {name} is {time}")
            found.append({"label": label, "file": variable, "strokes": strokes})
        usuls.append({"name": name, "time": time, "beats": beats, "unit": unit, "sections": sections, "patterns": found})
    return usuls


def starting_beats(strokes):
    """Return where each stroke starts, and where the last one ends."""
    starts, t = [], Fraction(0)
    for length, *_ in strokes:
        starts.append(t)
        t += length
    return starts, t


def lines(sections, strokes):
    """Split a cycle into lines to engrave, between groups; return their lengths."""
    starts, t = starting_beats(strokes)

    def crowded(start, end):
        return sum(start <= s < end for s in starts) > MOST_STROKES_PER_LINE

    result, begin = [], 0
    for groups in sections:
        end, ends = begin, []
        for group in groups:
            end += group
            # Never in the middle of a stroke.
            if end in starts or end == t:
                ends.append(end)
        # Equal lines if possible, so that what repeats lines up.
        for count in range(1, len(ends) + 1):
            size = Fraction(end - begin, count)
            cuts = [begin + size * i for i in range(count + 1)]
            if all(c in ends for c in cuts[1:]) and not any(map(crowded, cuts, cuts[1:])):
                break
        else:
            cuts = [begin]
            for this, after in zip(ends, ends[1:] + [None]):
                if after is None or crowded(cuts[-1], after):
                    cuts.append(this)
        result += [int(b - a) for a, b in zip(cuts, cuts[1:])]
        begin = end
    return result


# Marks everything belonging to stroke 5 with class="stroke k5", for the page to light up.
TAG_STROKES = r"""
#(define (tag-strokes context)
   (let ((count -1) (counted #f))
     (define (tag grob)
       (if (>= count 0)
           (ly:grob-set-property! grob 'output-attributes
             `((class . ,(format #f "stroke k~a" count))))))
     (make-engraver
       ((start-translation-timestep engraver) (set! counted #f))
       (listeners
         ((note-event engraver event)
           (if (not counted) (begin (set! count (+ count 1)) (set! counted #t)))))
       (acknowledgers
         ((note-head-interface engraver grob source) (tag grob))
         ((stem-interface engraver grob source) (tag grob))
         ((flag-interface engraver grob source) (tag grob))
         ((text-script-interface engraver grob source) (tag grob))))))
"""

# Keeps the syllables of one line clear of the line above.
SPACER = r"-\tweak outside-staff-priority #2000 ^\markup \with-dimensions #'(0 . 100) #'(0 . 1.5) \null"


def duration(beats, unit):
    whole = beats / unit
    dot = "." if whole.numerator == 3 else ""
    return f"{whole.denominator // (2 if dot else 1)}{dot}"


def source(usul, pattern, commands):
    """Return a LilyPond file that engraves one pattern."""
    unit, sections = usul["unit"], usul["sections"]
    notes = {"dum": "kdl", "tek": "kdh", "both": "<kdh kdl>"}
    music = " ".join(
        f"\\stem{'Up' if drum == 'dum' else 'Down'} {notes[drum]}{duration(length, unit)}"
        f"{'^' if drum == 'dum' else '_'}\\{commands[syllable]}"
        for length, syllable, drum in pattern["strokes"]
    )
    # A dotted barline after each group, unless a stroke is still sounding.
    starts, bars, beat = starting_beats(pattern["strokes"])[0], "", 0
    for group in (g for s in sections for g in s):
        beat += group
        bars += f"s{unit}*{group} " + ('\\bar "!" ' if beat in starts else "")
    split = lines(sections, pattern["strokes"])
    breaks = " \\break ".join(f"s{unit}*{n}{SPACER if i else ''}" for i, n in enumerate(split))
    width = min(190, 30 + 11 * len(pattern["strokes"]))
    return rf"""\version "2.26.0"
\include "lib/makam-includes.ily"
{TAG_STROKES}
\header {{ tagline = ##f }}
\paper {{ indent = 0 line-width = {width}\mm page-breaking = #ly:one-page-breaking oddFooterMarkup = ##f evenFooterMarkup = ##f }}
\score {{
  \new DrumStaff <<
    \kudumstaff
    \numericTimeSignature
    \time {usul["time"]}
    \new DrumVoice {{ {bars}\bar "|." }}
    \new DrumVoice {{ {breaks} }}
    \new DrumVoice \with {{ \consists #tag-strokes }} {{ \autoBeamOff \drummode {{ {music} }} }}
  >>
  \layout {{ ragged-right = ##f \context {{ \Score \remove Bar_number_engraver }} }}
}}
"""



def page(template, usuls, images, names, scores):
    """Return the usul page. images has an SVG for each pattern's variable name."""
    data = []
    for usul in usuls:
        name = names[usul["name"] + "Text"]
        data.append(
            {
                "id": usul_id(usul["name"]),
                "name": name,
                "time": usul["time"],
                "beats": usul["beats"],
                "unit": usul["unit"],
                "sections": usul["sections"],
                "patterns": [
                    {
                        "label": p["label"],
                        "strokes": [[float(length), *rest] for length, *rest in p["strokes"]],
                        "image": image(images[p["file"]]),
                    }
                    for p in usul["patterns"]
                ],
                "scores": [
                    {key: s[key] for key in ("title", "credit", "a4", "letter")}
                    for s in scores
                    if s["usul"] == name
                ],
            }
        )
    text = json.dumps(data, ensure_ascii=False, separators=(",", ":")).replace("</", "<\\/")
    return template.replace("/*USULS*/", text)


def image(svg):
    """Return an engraved pattern for use inside the page, with some room around it."""
    svg = re.sub(r"<style.*?</style>", "", svg[svg.index("<svg") :], flags=re.S)
    x, y, width, height = map(float, re.search(r'viewBox="([^"]*)"', svg)[1].split())
    box = f'viewBox="{x - 0.3:.2f} {y - 1:.2f} {width + 0.6:.2f} {height + 2:.2f}"'
    return re.sub(r' width="[^"]*" height="[^"]*" viewBox="[^"]*"', f' aria-hidden="true" {box}', svg, count=1)


def usul_id(name):
    """DevriKebir is usuls.html#devri-kebir."""
    return re.sub(r"(?<=[a-z])(?=[A-Z])", "-", name).lower()


if __name__ == "__main__":
    NOTATION, OUT = map(Path, sys.argv[1:])
    COMMANDS = {text: name for name, text in Library(NOTATION).syllables.items()}
    for each in read(NOTATION):
        for one in each["patterns"]:
            (OUT / f"{one['file']}.ly").write_text(source(each, one, COMMANDS), encoding="utf-8")
