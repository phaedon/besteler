# Score editor prototype

Click a note in the browser, move it with the arrow keys, and choose its accidental. To add,
remove or change notes, shift-click to select some, press Enter and type. The note moves at
once, and LilyPond, which also runs in the browser, redraws the page.

## On the website

`bazel build //:site` puts the editor in `editor/`, with LilyPond and a copy of the scores and
`lib/`. Readers sign in with GitHub to send a correction, which becomes a pull request. A small
function does that: see [`worker/`](worker/README.md). Each score on the website has an
"Edit" button that opens it in the editor.

## On your own computer

Here the button "Create pull request" pushes the correction to a new branch and opens a pull
request from your account, with the GitHub login of the `gh` command.

    editor/fetch-engine.sh          # once: about 30 MB, into editor/vendor
    python3 editor/serve.py         # then open http://localhost:8137/editor/index.html
    node --test editor/source.test.mjs

Choose a score from the menu. Changes stay until you close or reload the page.

The scores and `lib/` come from GitHub, not from the files on your computer. Under "Version",
choose `main` or an open pull request that has scores. For a pull request, the button adds
your correction to it as a commit.

## Files

`source.mjs` changes the source, `settings.ily` links notes on the page to it, and `app.mjs`
is the page. `serve.py` serves it here, and `make_site.py` writes it for the website. LilyPond comes from [our fork](https://github.com/phaedon/lilypond-wasm) of
[goodgriefgnome/lilypond-wasm](https://github.com/goodgriefgnome/lilypond-wasm).

## License

The files here are under the [MIT license](../LICENSE-CODE), like the rest of the code in this
repository. LilyPond is under the GPL-3.0, and `fetch-engine.sh` downloads its license and
those of its libraries into `vendor/`. Anyone who publishes the editor together with LilyPond
has to follow the GPL-3.0 for the two as a whole: include those licenses, and offer the source
of the same version of LilyPond and its libraries. The scores, `lib/` and the rest of the
website keep their own licenses.
