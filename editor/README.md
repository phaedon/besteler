# Score editor prototype

Click a note in the browser, move it with the arrow keys, and choose its accidental. To
add, remove or change notes, shift-click to select some, press Enter and type. The note moves at once, and
LilyPond, which also runs in the browser, redraws the page. Nothing is saved: the page shows
the change to the source that would become a pull request.

    editor/fetch-engine.sh          # once: about 30 MB, into editor/vendor
    python3 editor/serve.py         # then open http://localhost:8137/editor/index.html
    node --test editor/source.test.mjs

Choose a score from the menu. Changes stay until you close or reload the page.

`source.mjs` changes the source, `settings.ily` links notes on the page to it, and `app.mjs`
is the page. LilyPond comes from
[our fork](https://github.com/phaedon/lilypond-wasm) of
[goodgriefgnome/lilypond-wasm](https://github.com/goodgriefgnome/lilypond-wasm), which is
GPL-3.0.
