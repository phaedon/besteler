# Score editor prototype

Click a note in the browser, move it with the arrow keys, and choose its accidental. To
add, remove or change notes, shift-click to select some, press Enter and type. The note moves at once, and
LilyPond, which also runs in the browser, redraws the page. The page shows the change to the
source. "Create pull request"
pushes it to a new branch and opens a pull request from your account, with the GitHub login of
the `gh` command. That only works on your own computer.

    editor/fetch-engine.sh          # once: about 30 MB, into editor/vendor
    python3 editor/serve.py         # then open http://localhost:8137/editor/index.html
    node --test editor/source.test.mjs

Choose a score from the menu. Changes stay until you close or reload the page.

`source.mjs` changes the source, `settings.ily` links notes on the page to it, and `app.mjs`
is the page. LilyPond comes from
[our fork](https://github.com/phaedon/lilypond-wasm) of
[goodgriefgnome/lilypond-wasm](https://github.com/goodgriefgnome/lilypond-wasm), which is
GPL-3.0.
