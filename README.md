# besteler

**Read the scores: <https://phaedon.github.io/besteler/>**

Turkish classical / Ottoman music engraved with [LilyPond](https://lilypond.org),
plus the shared library of makam, usul and text definitions the scores are built on.

*Beste* is a composition; *besteler* is the plural.

## Building

You need **LilyPond 2.26 or newer** and `make`.

    brew install lilypond      # macOS

On Linux, check `lilypond --version` first, since distribution packages are often
older. Current binaries for every platform are at <https://lilypond.org/download.html>.

Then, from the top of the repo:

    make            # engrave every score into build/
    make -j4        # the same, in parallel
    make check      # rebuild everything, failing on any LilyPond warning
    make site       # also write build/index.html, linking to every PDF
    make clean      # delete build/

For a single score:

    make build/instrumental/Ussak_SS-aziz_dede.pdf

or without `make`:

    lilypond scores/instrumental/Ussak_SS-aziz_dede.ly

Run it from the top of the repo, because scores include the shared library as
`lib/makam-includes.ily`. In [Frescobaldi](https://frescobaldi.org), add the full
path of the repo to the LilyPond include path in the preferences.

### With Bazel

[Bazel](https://bazel.build) is an alternative to `make` that downloads the right
LilyPond for you, on macOS or x86_64 Linux. Install
[Bazelisk](https://github.com/bazelbuild/bazelisk) (`brew install bazelisk`), then:

    bazel build //...                                      # every score
    bazel build //scores/instrumental:Ussak_SS-aziz_dede   # a single score

PDFs go in `bazel-bin/scores/`, and LilyPond warnings are errors. New scores in
the existing folders are picked up automatically; a new folder needs a copy of
`scores/vocal/BUILD.bazel`.

It uses [rules_lilypond](https://github.com/rpwoodbu/rules_lilypond) with a small
patch, explained in `MODULE.bazel`. Text fonts still come from your system.

## Layout

| Path | Contents |
| --- | --- |
| `scores/instrumental/` | Peşrev, saz semâîsi, longa |
| `scores/vocal/` | Beste |
| `lib/` | Shared library |
| `scripts/make_index.py` | Writes the index page for the website |
| `patches/` | Changes to `rules_lilypond`, for the Bazel build |
| `build/` | Generated PDFs (not committed) |

The library:

| File | Contents |
| --- | --- |
| `makam-includes.ily` | The one file scores include; pulls in the four below and `turkish-makam.ly` |
| `makam-notation.ily` | Staff style, segno/coda, tuplets, text spanners |
| `usul-notation.ily` | Usul time signatures, beaming, barlines, drum patterns |
| `makam-paper-settings_letterALL.ily` | US Letter page, titles and headers |
| `makam-text.ily` | Makam, form, usul and composer names with diacritics |

Note names, accidentals and makam key signatures come from `turkish-makam.ly`,
which ships with LilyPond.

The remaining files are alternative paper settings and experiments that no score
currently includes.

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

## Automatic builds

GitHub Actions runs `make check` on every pull request and every push to `master`
(see `.github/workflows/scores.yml`).

- **Pull requests:** the PDFs are attached to the workflow run as `scores`.
- **`master`:** the PDFs are published to the website linked at the top.

New scores appear on the site automatically.

## Upgrading LilyPond

When a new stable version comes out, commit your work, then:

    convert-ly -e lib/*.*ly scores/*/*.ly
    make check
    git diff

`convert-ly` updates old syntax and the `\version` lines, but it can't fix
everything. Read its "Not smart enough" messages, and look at the PDFs as well:
some changes alter the output without any warning.

Then update `LILYPOND_VERSION` and `LILYPOND_SHA256` in
`.github/workflows/scores.yml` so the automatic builds use the same version.
