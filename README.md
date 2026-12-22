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

    make build/aaa-instrumental/Ussak_SS-aziz_dede.pdf

or without `make`:

    lilypond -I "$PWD/aaa-makam-inits" bbb-pieces/aaa-instrumental/Ussak_SS-aziz_dede.ly

The `-I` flag is required: it is how scores find the shared library. In
[Frescobaldi](https://frescobaldi.org), add the full path of `aaa-makam-inits` to
the LilyPond include path in the preferences instead.

## Layout

| Path | Contents |
| --- | --- |
| `bbb-pieces/aaa-instrumental/` | Peşrev, saz semâîsi, longa |
| `bbb-pieces/bbb-vocal/` | Beste |
| `aaa-makam-inits/` | Shared library |
| `scripts/make_index.py` | Writes the index page for the website |
| `build/` | Generated PDFs (not committed) |

The library:

| File | Contents |
| --- | --- |
| `makam-DEV.ly` | Note names, accidentals and makam key signatures |
| `makam-includes.ly` | Pulls in the four files below |
| `makam-notation.ly` | Staff style, segno/coda, tuplets, text spanners |
| `usul-notation.ly` | Usul time signatures, beaming, barlines, drum patterns |
| `makam-paper-settings_letterALL.ly` | US Letter page, titles and headers |
| `makam-text.ly` | Makam, form, usul and composer names with diacritics |

The remaining files are alternative paper settings and experiments that no score
currently includes.

## Writing a score

The easiest start is to copy an existing piece. Every score begins with:

```lilypond
\version "2.26.0"

\include "makam-DEV.ly"
\include "makam-includes.ly"
```

**Accidentals** are suffixes on the note name, measured in ninths of a whole tone:

| | Koma (1) | Bakiye (4) | Küçük mücenneb (5) | Büyük mücenneb (8) |
| --- | --- | --- | --- | --- |
| Sharp | `fc` | `fb` | `fk` | `fbm` |
| Flat | `bfc` | `bfb` | `bfk` | `bfbm` |

So `fb` is F *sharp* bakiye, not F flat.

**Library names are capitalised and case-sensitive:**

| | Example |
| --- | --- |
| Key signature | `\key c \Ussak` (always written with `c`) |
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

    convert-ly -e aaa-makam-inits/*.ly bbb-pieces/*/*.ly
    make check
    git diff

`convert-ly` updates old syntax and the `\version` lines, but it can't fix
everything. Read its "Not smart enough" messages, and look at the PDFs as well:
some changes alter the output without any warning.

Then update `LILYPOND_VERSION` and `LILYPOND_SHA256` in
`.github/workflows/scores.yml` so the automatic builds use the same version.
