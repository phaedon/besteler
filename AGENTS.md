# Notes for coding agents

Read `README.md` first: it covers the layout, file names, how scores are written, and
the build.

- **To transcribe a PDF or scan into a score,** follow every step of
  `.github/agents/transcribe-score.agent.md`.
- Build with `bazel build //...`. LilyPond warnings are errors: fix the cause, never
  the check.
- Run `tools/format_scores.py` on any score you change.
- The key signature doesn't change note names. Each note carries its own accidental, and
  `fb` is F *sharp* bakiye.
- Every score uses `lib/`, so a change there can alter all of them.
- This repository is public. Don't commit source scans.
- Don't add playback of the scores' melodies. The sound on the usul page is fine.
