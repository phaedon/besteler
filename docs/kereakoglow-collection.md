# The Kereakoglow Collection

Two books and some loose sheets of music written out in the early 1900s by Konstantinos
Nikolaou Kereakoglow (1888–1974), a musician from the village of Kapi on Lesvos. Many of
the Ottoman pieces are his own versions of well-known works. Panayotis League
describes the collection in two works. The dissertation also has a catalogue of it:

- League, Panayotis. *Echoes of the Great Catastrophe: Re-Sounding Anatolian Greekness in
  Diaspora*. Ann Arbor: University of Michigan Press, 2021.
  <https://doi.org/10.3998/mpub.11502911>.
- League, Panayotis Fragkiskos. "Echoes of the Great Catastrophe: Re-Sounding Anatolian
  Greekness in Diaspora." PhD diss., Harvard University, 2017.
  <https://nrs.harvard.edu/urn-3:HUL.InstRepos:40046453>.

These rules are for transcribing it, in addition to
`.github/agents/transcribe-score.agent.md`. Where the two differ, follow these.

## Titles and credits

- The title is the Turkish one, from the library's names as usual. His own Greek title
  goes under it in parentheses, spelled as he wrote it. For a song, the opening words in
  Turkish come first.
- The composer is whoever wrote the piece, if known. He almost never names them. If the
  composer isn't known, say so in the pull request and use `anonim`.
- `scribe` is his name and dates. It's printed as a signature at the bottom of the first page.
- `musicsource` is the collection, with the book and pages, in English.
- `collection` is always the same, so that the scores can be listed together later.

For example:

```lilypond
subtitleText = \markup {"(Πιστρέφη ουσάκη)"}
musicsource = \markup {"Kereakoglow Collection, Book I, p. 23"}
scribe = "Konstantinos Nikolaou Kereakoglow (1888–1974)"
collection = "Kereakoglow Collection"
```

He wrote out some pieces twice. If the file name is taken, add the book and page as the
fourth part, or to the end of it for a song: `kereakoglow-book-1-p-29`.

## Pitches

- He wrote plain sharps and flats, and left the makam's intervals to the player. Write
  modern makam accidentals instead, as step 4 of the agent's instructions explains.
- Keep the pitch he wrote at. Most pieces are at the standard Turkish pitch, but some
  aren't: a saba piece may end on B. Give `\key` the tonic he used, such as `\key b \saba`,
  and say in the pull request that it isn't the usual one.
- Some key signatures are missing or wrong. Use the makam's, and list what he wrote.

## Rhythm and structure

- He wrote peşrevs in short bars, such as 2/4 or 4/4, not in the long usul. Keep his bars
  and time signature, and don't add dotted barlines for the long usul: some versions have
  extra bars, so the cycles don't come out even.
- These are his versions. Don't look at published scores of the same piece, and never change
  notes, ornaments, bars or the order of sections to match one.
- The pair of slanted strokes at the start of a staff only shows that the music goes on.
  A thick barline crossed by slanted strokes is a repeat sign, open towards the side that
  the strokes spread to. A wavy line after the last bar marks the end.

## Words

The words are in Turkish, spelled by ear in Greek letters, and usually written under the
piece and not under the notes. Print them after the music in modern Turkish spelling, and
don't try to fit them to the notes. Give his Greek spelling in the pull request, with any
words you couldn't identify. You may use the published lyrics to recognise a word, but
keep his wording where it differs.

## Pages

Many pages hold more than one piece, and many pieces run over to the next page. Transcribe
only the piece in the request, and check that you have all of it.
