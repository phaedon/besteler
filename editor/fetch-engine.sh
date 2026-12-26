#!/bin/sh
# Downloads LilyPond for the browser into editor/vendor, which isn't committed.
set -eu
cd "$(dirname "$0")"
commit=3fdfed40f746513b30ac2f4b73f332a587629594
release=https://github.com/goodgriefgnome/lilypond-wasm/releases/download/0.3.1

rm -rf vendor
mkdir -p vendor/dist
curl -fsSL "https://codeload.github.com/goodgriefgnome/lilypond-wasm/tar.gz/$commit" |
  tar xz -C vendor --strip-components 1 "lilypond-wasm-$commit/src" "lilypond-wasm-$commit/LICENSE" \
    "lilypond-wasm-$commit/licenses"
for file in lilypond.mjs lilypond.wasm runtime.data.bin; do
  curl -fsSL -o "vendor/dist/$file" "$release/$file"
done
shasum -a 256 -c <<SUMS
6415f64d04e05d8deef1644dcfe9d4968b3b452ac4b340ebd06da31e8295a961  vendor/dist/lilypond.mjs
66b4a630cfd536eb7e6b921f889c6b2ec7a9cdaada07260db787c8a0f2ed406d  vendor/dist/lilypond.wasm
513c83e0e6d8b83dfce494d37b7ef59c63d9241202df0b83b1eb93c013eb089b  vendor/dist/runtime.data.bin
SUMS

# Keep the links from notes to their place in the source, and let the page choose the backend.
perl -0pi -e "s/\['-dno-point-and-click', '-o'/['-o'/; s/(  includeSettings,\n)/  includeSettings,\n    extraArgs = [],\n/; s/(  args\.push\(\.\.\.outputFlags\))/\$1\n  args.push(...extraArgs)/" vendor/src/runtime.mjs
grep -q 'args.push(...extraArgs)' vendor/src/runtime.mjs
! grep -q 'no-point-and-click' vendor/src/runtime.mjs
