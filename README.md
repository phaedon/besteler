# Modal Music Treasury

**Read the scores: <https://phaedon.github.io/modal-music-treasury/>**

Makam and related music from Turkey, Greece, the Balkans and their neighbours,
engraved with [LilyPond](https://lilypond.org), plus the shared library of makam, usul
and text definitions the scores are built on.

**Found a mistake, or have a score to add?** See [how to contribute](CONTRIBUTING.md). You
don't need to know LilyPond.

## Adam Good

This collection exists because of **Adam Good**. For some two decades he has engraved
Turkish classical music in LilyPond and shared his scores generously with friends and
collaborators. Many of the scores here are his work, a small sample of a much larger
library, and so are the foundations of the makam, usul and text definitions they're
built on.

His work reaches well beyond this repository. He worked with LilyPond's developers to
bring [native support for Turkish classical music](https://lilypond.org/doc/v2.27/Documentation/notation/turkish-classical-music)
into LilyPond itself. He is the author of `turkish-makam.ly`, the file that provides the
note names, accidentals and makam key signatures for every score here, and that now
ships with LilyPond for anyone to use.

Thank you, Adam. Most saz semâîsi are in ten, but yours go to eleven.

## Building

Install [Bazelisk](https://github.com/bazelbuild/bazelisk), which runs the right
version of [Bazel](https://bazel.build):

    brew install bazelisk      # macOS

Bazel then downloads LilyPond itself, on macOS or x86_64 Linux. The website also
needs `python3`. From anywhere in the repo:

    bazel build //...                                                    # everything
    bazel build //scores/instrumental:ussak_saz-semai_neyzen-aziz-dede   # a single score
    bazel build //:site                                                  # the website

Every score is made on US Letter paper and, with `_a4` added to its name, on A4. The
build fails if the two have different numbers of pages. To fix that, adjust the
spacing in the score's `\paper` block.

PDFs go in `bazel-bin/scores/`, and the website in `bazel-bin/site/`: open
`index.html` there to browse every score. LilyPond warnings are errors.

New scores in the existing folders are picked up automatically. A new folder under
`scores/` only needs a copy of `scores/vocal/BUILD.bazel`.

The build uses [rules_lilypond](https://github.com/rpwoodbu/rules_lilypond). Text
fonts still come from your system.

### Editing with Frescobaldi

[Frescobaldi](https://frescobaldi.org) needs its own **LilyPond 2.26 or newer**
(`brew install lilypond`, or <https://lilypond.org/download.html>). Add the full path
of the repo to the LilyPond include path in the preferences, because scores include
the shared library as `lib/makam-includes.ily`.

## Layout

| Path | Contents |
| --- | --- |
| `scores/instrumental/` | Peşrev, saz semâîsi, longa |
| `scores/vocal/` | Beste |
| `lib/` | Shared library |
| `site/` | Bazel rules for the scores and website, and what makes its pages |
| `editor/` | The [score editor](editor/README.md), which corrects scores in the browser |
| `tools/` | The score formatter, the script for `names.toml`, and the before-and-after comparison of PDFs |
| `docs/` | Images for this README |

The library:

| File | Contents |
| --- | --- |
| `makam-includes.ily` | The one file scores include; pulls in the `.ily` files below and `turkish-makam.ly` |
| `makam-notation.ily` | Staff style, section names, segno/coda, tuplets, text spanners |
| `usul-notation.ily` | Usul time signatures, beaming, barlines, drum patterns |
| `usul-engraving.ily` | What the usuls are built from: beams, barlines and the kudüm staff |
| `page-layout.ily` | US Letter or A4 page, fonts, bar numbers, titles, headers and footers |
| `names.toml` | Makam, form, usul and composer names with diacritics, and composers' years |
| `makam-names.ily` | The same names as LilyPond commands; made from `names.toml` |
| `makam-text.ily` | Other words with diacritics, such as "Hâne" and "Usûlü:" |

Note names, accidentals and makam key signatures come from `turkish-makam.ly`,
which ships with LilyPond.

## Naming a score

Files are named `makam_form_composer.ly`, for example
`tahir-buselik_saz-semai_kemani-riza-efendi.ly`:

- Use lower-case letters without accents or dots: `ussak`, not `Uşşak`.
- Put underscores between the parts, and hyphens between the words of one part.
- Spell everything out. The form is the plain word: `pesrev`, `saz-semai`, `longa`,
  `beste`.
- Name the composer as printed on the score.
- If needed, add a fourth part to tell pieces apart: the opening words of a vocal piece
  (`acem-asiran_beste_zekai-dede_bin-cefa-gorsem.ly`), or the version (`as-played`).

The build checks this, on your computer and on pull requests. A name in the wrong
format stops it straight away. Once the scores are engraved, `bazel build //...` or
`bazel build //:site` also compares the makam, form and composer with the score's
`\header` block, and suggests the right name if they differ.

The name becomes the PDF's web address, so renaming a score breaks links to it.

## Writing a score

The easiest start is to copy an existing piece. Every score begins with:

```lilypond
\version "2.26.0"

\include "lib/makam-includes.ily"
```

**Accidentals** are suffixes on the note name, named by their size in commas
(ninths of a whole tone):

| | Koma (1) | Bakiye (4) | Küçük mücenneb (5) | Büyük mücenneb (8) |
| --- | --- | --- | --- | --- |
| Sharp | `fc` | `fb` | `fk` | `fbm` |
| Flat | `bfc` | `bfb` | `bfk` | `bfbm` |

So `fb` is F *sharp* bakiye, not F flat.

**Key signatures** are lowercase and take the makam's own tonic, for example
`\key a \ussak`, `\key g \rast` or `\key f \acemasiran`. LilyPond's
[`turkish-makam.ly`](https://gitlab.com/lilypond/lilypond/-/blob/master/ly/turkish-makam.ly)
lists every makam with its tonic in a comment. With the wrong tonic you get the
wrong signature, and no warning.

**Everything else in the library is capitalised**, and names are case-sensitive:

| | Example |
| --- | --- |
| Usul | `\AksakSemai` |
| Barlines within an usul | `\DevriKebirBars` |
| Title text, upper / title case | `\UssakText` / `\UssakTextLC` |
| Section name | `\Hane "I." ""`, `\Hane "IV." \SenginSemaiText` |
| Drum pattern | `\HafifPattern`, or Kantemir's `\HafifKantemir` |

**The composer** goes in three fields of the `\header`. The name is also printed at the top of
every page after the first:

```lilypond
composername = \NeyzenAzizDede
composerdate = \NeyzenAzizDedeDATE
composerfield = \markup {\MuzikText \composername \composerdate}
```

**Whoever wrote the music down** goes in `scribe = "Adam Good"`, which prints "Transcription:
Adam Good" at the bottom left of the first page.

**Bar numbers** are printed at the start of each line by the library. Every full barline
starts a new number, and so does each first or second ending that has a barline before it.
In a long usul, end the bar with `\nibar "|"`, or `\nibar "||"` at the end of a section,
and not with `\bar`. Dotted barlines, `\nibar "!"`, don't count. New scores of long usuls use
`\dottedBars` instead, as in `sevk-efza_pesrev_tanburi-numan-aga.ly`. Bar checks work with it.

### Adding a name

Makams, forms, usuls, composers and poets are in `lib/names.toml`, one on each line, in
alphabetical order:

```toml
[makams]
Ussak = "Uşşak"

[people]
AhmetRasim = { name = "Ahmet Râsim Bey", born = "1864?", died = 1932 }
```

That makes the commands `\UssakText` (UŞŞAK), `\UssakTextLC` (Uşşak), `\AhmetRasim` and
`\AhmetRasimDATE`. The comments in the file explain the rest.

The commands are in `lib/makam-names.ily`, which `bazel build` updates by itself before it
starts (see `tools/bazel`). Without Bazel, such as in Frescobaldi, run this after changing
`names.toml`:

    tools/make_names.py

Either way, commit both files. Pull requests fail if they don't match. Updating needs
[uv](https://docs.astral.sh/uv/) or Python 3.11 or later.

### Formatting

To tidy the indentation, braces and trailing spaces of every score (needs
[uv](https://docs.astral.sh/uv/)):

    tools/format_scores.py

Add file names to format only those. Frescobaldi's own Format command does the same,
if it's set to indent by two spaces. Pull requests get a warning about scores that
need formatting, but can still be merged.

Where to break the lines of music is up to you. One bar per line makes mistakes
easiest to find; in a long usul, one phrase per line may read better.

## Automatic builds

GitHub Actions runs `bazel build //...` on every pull request and every push to `main`
(see `.github/workflows/scores.yml`).

- **Pull requests:** a comment links to the PDFs of new scores, and lists the pages of
  existing ones that look different, with a
  [before-and-after report](#seeing-what-changed). It's updated after every build. All the
  PDFs together are attached to the workflow run as `scores`.
- **`main`:** the PDFs are published to the website linked at the top.

New scores appear on the site automatically, with an image of their first line. The
makam, form, usul and composer menus are filled in from each score's `\header`:
`titleLC`, `formLC`, `usulname` and `composername`.

A score with a `collection` in its `\header` is also listed on that collection's own page,
such as `kereakoglow.html`. To add a collection, add its name, an introduction and
further reading to `COLLECTIONS` in `site/make_index.py`.

### The usul page

`usuls.html` shows and plays the drum patterns in `lib/usul-notation.ily`: correct a
pattern there, and the notation, timeline and sound all follow. To add an usul, write
its pattern like the others there, then add a line to `USULS` in `site/usuls.py`. The
build stops if a pattern doesn't add up to its time signature.

Some usuls in the library aren't on the page, because they have no pattern yet or only
a copy of another usul's: Beste Devr-i Revân, Darb-ı Fetîh, Darbeyn, Evsat, Karşılama,
Lenk Fahte, Nim Berefşân, Nim Sakîl, Oynak, Remel, Tamzara and Zeybek.

## Seeing what changed

A small edit to a score can move notes all over the page, and the source doesn't show
that. So every pull request gets a comment naming the PDFs that look different, with a
link to a report that lays the old and new pages on top of each other:

![Three staves with the changed bars highlighted in yellow, the old notes in red and the new ones in blue](docs/visual-comparison.png)

- **Red** is the old version, and **blue** is the new one.
- **Grey** is unchanged.
- **Yellow** marks the areas to look at.

Buttons at the top of the report switch between this view and the plain pages from
before and after.

Notes that moved by less than about half a millimetre stay grey. If a PDF has only
shifts that small, the comment lists it under "Differences too small to show" and the
report leaves it out. To change the sensitivity, edit `TOLERANCE` in
`tools/compare_pdfs.py`. New and removed scores are named in the comment too, but not
shown.

To make the report yourself (needs [uv](https://docs.astral.sh/uv/)), keep a copy of
the website from before your change and compare:

    bazel build //:site && cp -RL bazel-bin/site /tmp/before
    # make your changes
    bazel build //:site && tools/compare_pdfs.py /tmp/before bazel-bin/site /tmp/changes.html

## Upgrading LilyPond

Bazel's LilyPond version is set by `rules_lilypond`, so move to a release with the
new version in `MODULE.bazel`. Then, with the new LilyPond also installed for its
`convert-ly`, commit your work and run:

    convert-ly -e lib/*.*ly scores/*/*.ly
    bazel build //...
    git diff

`convert-ly` updates old syntax and the `\version` lines, but it can't fix
everything. Read its "Not smart enough" messages, and look at the
[before-and-after report](#seeing-what-changed) on the pull request: some changes
alter the output without any warning.

## License

- **Scores:** the files in `scores/`, and the PDFs and images made from them, are under
  [CC BY-NC 4.0](https://creativecommons.org/licenses/by-nc/4.0/). You can share and
  adapt them for non-commercial purposes if you give credit. The full text is in
  [`LICENSE-SCORES`](LICENSE-SCORES).
- **Everything else:** the shared library in `lib/`, the website and the build are under
  the [MIT license](LICENSE-CODE).

The license for the scores covers our engravings, not the music itself. Many of the
pieces are old enough to be in the public domain, but some are not, and their composers,
lyricists or publishers keep their rights. A score with its own copyright notice follows
that notice.

Every page has the license and the address of this repository in small print at the bottom
right. When a composer or another rights holder has their own terms, put their notice in the
score's `\header`. It's printed at the bottom left of every page, and the small print
then leaves the license out:

    copyright = "© 2014 Phaedon Ioannis Sinis. Free to download, print and perform with credit."

For two lines, see
[`kurdili-hicazkar_saz-semai_phaedon-sinis.ly`](scores/instrumental/kurdili-hicazkar_saz-semai_phaedon-sinis.ly).
