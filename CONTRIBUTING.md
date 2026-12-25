# Contributing

You don't need to know LilyPond, or anything about programming, to help here. The most
useful thing you can do is play through a score and tell us what's wrong with it.

You need a free [GitHub](https://github.com) account. Everything here is public, including
your comments and any scans you attach.

| You want to | Do this |
| --- | --- |
| Correct a score on the [website](https://phaedon.github.io/modal-music-treasury/) | [Fill in a correction](https://github.com/phaedon/modal-music-treasury/issues/new?template=correction.yml) |
| Correct a new score that isn't on the website yet | Comment on its [pull request](https://github.com/phaedon/modal-music-treasury/pulls) |
| Have a scan turned into a score | [Fill in a transcription request](https://github.com/phaedon/modal-music-treasury/issues/new?template=transcription-request.yml) |
| Edit or add LilyPond files yourself | [Open a pull request](#editing-the-files-yourself) |

## Correcting a score

Write a list in plain language, as you would to another musician. For example:

> - Bar 3: this is a hicaz tetrachord on D, so the F needs a sharp.
> - Bar 12: the last two notes should be sixteenths, not eighths.
> - Words, second line: "sevda", not "seyda".

- **Say which score,** with a link to its PDF if you can. One issue per score, please.
- **Say where,** by bar number. The small number at the start of each line of music is the
  number of its first bar. It's in brackets if the line begins in the middle of that bar.
  First and second endings count as separate bars. In a long usul, also say which part of
  the bar you mean, such as "after the second dotted barline".
- **Say what it should be,** not only that it's wrong. Naming the makam or tetrachord
  helps, because it settles the size of the accidentals too.
- **Say how you know:** the original page, another edition, or how it's usually played.
  A score can be right about its source and still differ from the version you know.
- **If you're not sure, say so.** A question is useful too.

Phaedon reads the list and then has an AI agent make the changes. Please look at the new
PDF afterwards, because the agent can misunderstand.

## Checking a new score

New transcriptions wait in a [pull request](https://github.com/phaedon/modal-music-treasury/pulls)
until someone who knows the music has checked them. The description has a "To check" list
of the places that were hard to read. To see the score:

1. Open the pull request and its **Checks** tab.
2. Choose **Scores**, and download **scores** under **Artifacts**. You have to be signed in.
3. Unzip it, and open the PDF.

Compare it with the scan, which is in the issue that the pull request names. Then put all
your corrections in one comment, in the same style as above. If everything is right, say
that too.

## Asking for a transcription

Fill in the [transcription request](https://github.com/phaedon/modal-music-treasury/issues/new?template=transcription-request.yml),
with one piece per request.

- A photo is fine if it's sharp, evenly lit and shows the whole page. Shrink very large
  photos to about 1 MB, or the upload can be slow.
- Only attach a scan that you're allowed to make public. If the piece or the edition may
  still be in copyright, say so.
- Put in everything you know. Information you add after the agent has started won't
  reach it.

Phaedon starts the agent, since each transcription uses paid AI credits. Collaborators
with a paid Copilot plan can start it themselves: under **Assignees** on the issue, choose
**Copilot**, then the agent `transcribe-score` and the model Claude Opus 5.6.

## Editing the files yourself

The [README](README.md) explains how to build the scores, how files are named and how a
score is written.

- **Collaborators** can make a branch in this repository.
- **Everyone else** can [fork it](https://docs.github.com/en/pull-requests/collaborating-with-pull-requests/working-with-forks/fork-a-repo)
  and open a pull request from there.

Before you open it, run `tools/format_scores.py` on the scores you changed, and
`bazel build //...`. If you can't, open it anyway: the same build runs on GitHub. Keep to
one piece per pull request, and say what your source was. Please don't commit scans.

You're welcome to use any AI tool. For a transcription, have it follow
[`transcribe-score.agent.md`](.github/agents/transcribe-score.agent.md), and check the
result against the scan yourself.

## Credit and license

If you wrote the score out, or someone else did, tell us how to name them on it. By
contributing, you agree that your work is shared under this repository's
[licenses](README.md#license): CC BY-NC 4.0 for scores, and MIT for everything else.
