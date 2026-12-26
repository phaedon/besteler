"""Rules for engraving a folder of scores and publishing them as a website."""

load("@rules_lilypond//lilypond:defs.bzl", "lilypond_pdf")
load("@rules_lilypond//lilypond/private:provider.bzl", "LilyPondProvider")

FirstLineInfo = provider(
    doc = "Images of the first line of scores, and what made them.",
    fields = {
        "images": "A depset of .preview.svg files.",
        "lilypond": "LilyPond, as a list of FilesToRunProviders.",
        "lilypond_files": "A depset of the files that come with LilyPond.",
        "library": "A depset of the files that scores include.",
    },
)

def _merge(targets):
    infos = [target[FirstLineInfo] for target in targets]
    return FirstLineInfo(
        images = depset(transitive = [info.images for info in infos]),
        # They're all the same one.
        lilypond = [info.lilypond[0] for info in infos if info.lilypond][:1],
        lilypond_files = depset(transitive = [info.lilypond_files for info in infos]),
        library = depset(transitive = [info.library for info in infos]),
    )

def _first_line_aspect_impl(target, ctx):
    attr = ctx.rule.attr
    if ctx.rule.kind != "lilypond_pdf":
        return _merge([src for src in getattr(attr, "srcs", []) if FirstLineInfo in src])

    library = depset(transitive = [dep[LilyPondProvider].includes for dep in attr.deps])
    lilypond = attr._lilypond[DefaultInfo].files_to_run
    lilypond_files = attr._lilypond[DefaultInfo].default_runfiles.files

    # One image per score is enough.
    if target.label.name.endswith("_a4"):
        return FirstLineInfo(
            images = depset(),
            lilypond = [lilypond],
            lilypond_files = lilypond_files,
            library = library,
        )

    images = []
    for src in ctx.rule.files.srcs:
        name = src.basename.removesuffix(".ly")
        image = ctx.actions.declare_file(name + ".preview.svg")
        args = ctx.actions.args()
        args.add_all([
            "--svg",
            # Making the PDF reports the warnings. This would add one about PNGs.
            "--loglevel=ERROR",
            "-dpreview",
            "-dno-include-book-title-preview",
            "-dno-print-pages",
            "-dno-point-and-click",
        ])
        args.add(ctx.file._settings, format = "-dinclude-settings=%s")
        args.add("--include", ".")
        args.add("--output", image.path.removesuffix(".preview.svg"))
        args.add(src)
        ctx.actions.run(
            outputs = [image],
            inputs = depset([src, ctx.file._settings], transitive = [library]),
            # The same LilyPond that makes the PDF.
            executable = lilypond,
            arguments = [args],
            env = {"HOME": "/tmp"},
            mnemonic = "LilyPondFirstLine",
            progress_message = "Rendering first line %{output}",
        )
        images.append(image)
    return FirstLineInfo(
        images = depset(images),
        lilypond = [lilypond],
        lilypond_files = lilypond_files,
        library = library,
    )

_first_line_aspect = aspect(
    doc = "Engraves the first line of each score as an image.",
    implementation = _first_line_aspect_impl,
    attr_aspects = ["srcs"],
    attrs = {
        "_settings": attr.label(
            default = "//site:first-line.ily",
            allow_single_file = True,
        ),
    },
)

_NAME_CHARACTERS = "abcdefghijklmnopqrstuvwxyz0123456789-"

def _name_problems(name):
    """Returns what is wrong with the format of a score's name, if anything."""
    parts = name.split("_")
    problems = []
    if len(parts) < 3:
        problems.append("it needs a makam, a form and a composer, with underscores between them")
    if len(parts) > 4:
        problems.append("it has %d parts, but 4 is the most: use hyphens between the words of one part" % len(parts))
    if parts[-1] == "a4":
        problems.append("the ending _a4 is reserved for the A4 version, which is made automatically")
    for part in parts:
        if not part:
            problems.append("it has an underscore with nothing before or after it")
        elif [c for c in part.elems() if c not in _NAME_CHARACTERS]:
            problems.append("\"%s\" may only have the letters a-z (lower case, no accents), digits and hyphens" % part)
        elif part.startswith("-") or part.endswith("-") or "--" in part:
            problems.append("\"%s\" may only have single hyphens, between words" % part)
    return problems

def _check_names(names):
    """Stops the build if any score's name has the wrong format.

    make_index.py checks that the names match what the scores say.
    """
    errors = []
    for name in names:
        problems = _name_problems(name)
        if problems:
            errors.append("\n  - ".join(
                ["%s/%s.ly" % (native.package_name(), name)] + problems,
            ))
    if errors:
        fail("\n\nScores must be named makam_form_composer.ly:\n\n" +
             "\n\n".join(errors) +
             "\n\nSee \"Naming a score\" in README.md.\n")

def score_folder():
    """Makes PDF targets for the .ly files here, plus :scores for the website.

    x.ly gives :x on US Letter paper and :x_a4 on A4.
    """
    sources = native.glob(["*.ly"])
    names = [source.removesuffix(".ly") for source in sources]
    _check_names(names)
    for name in names:
        lilypond_pdf(
            name = name,
            srcs = [name + ".ly"],
            deps = ["//lib"],
        )

        # The same score, on A4. Adding to its first line keeps the line numbers
        # in error messages right.
        native.genrule(
            name = name + "_a4_source",
            srcs = [name + ".ly"],
            outs = [name + "_a4.ly"],
            cmd = "(printf '#(define paperSize \"a4\") '; cat $<) > $@",
        )
        lilypond_pdf(
            name = name + "_a4",
            srcs = [name + "_a4.ly"],
            deps = ["//lib"],
        )
    native.filegroup(
        name = "scores",
        srcs = sources + names + [name + "_a4" for name in names],
        visibility = ["//:__pkg__"],
    )

def _usul_images(ctx, info):
    """Engraves each usul pattern on the usul page. Returns a folder of images."""
    sources = ctx.actions.declare_directory(ctx.label.name + "_usuls_ly")
    args = ctx.actions.args()
    args.add_all([ctx.file._usuls, ctx.file._notation])
    args.add_all([sources], expand_directories = False)
    ctx.actions.run_shell(
        outputs = [sources],
        inputs = [ctx.file._usuls, ctx.file._notation],
        command = 'exec python3 "$@"',
        arguments = [args],
        use_default_shell_env = True,
        mnemonic = "UsulSources",
        progress_message = "Reading usul patterns",
    )

    images = ctx.actions.declare_directory(ctx.label.name + "_usuls_svg")
    args = ctx.actions.args()
    args.add_all([
        "--svg",
        # At the usual level it says that cropping doesn't make PDFs.
        "--loglevel=ERROR",
        "-dcrop",
        "-dno-point-and-click",
        # Four at a time.
        "-djob-count=4",
        "--include",
        ".",
        "--output",
        images.path,
    ])
    args.add_all([sources])
    ctx.actions.run(
        outputs = [images],
        inputs = depset([sources], transitive = [info.library]),
        executable = info.lilypond[0],
        arguments = [args],
        env = {"HOME": "/tmp"},
        mnemonic = "LilyPondUsuls",
        progress_message = "Engraving usul patterns",
    )
    return images

def _editor(ctx, info):
    """Makes the score editor. Returns its folder."""
    files = {}
    for file in ctx.files._editor_page:
        files[file.basename] = file
    for file in ctx.files._engine:
        # Its path from the top of its own repository.
        files["vendor/" + file.short_path.split("/", 2)[2]] = file
    for file in ctx.files._engine_files:
        files["vendor/dist/" + file.basename] = file
    for file in ctx.files.scores + info.library.to_list():
        if file.is_source and file.extension in ["ly", "ily"] and not file.owner.repo_name:
            files[file.short_path] = file

    out = ctx.actions.declare_directory(ctx.label.name + "_editor")
    args = ctx.actions.args()
    args.add(ctx.file._editor_script)
    args.add_all([out], expand_directories = False)
    args.add_all(["%s=%s" % (path, file.path) for path, file in files.items()])
    ctx.actions.run_shell(
        outputs = [out],
        inputs = files.values() + [ctx.file._editor_script, ctx.file._editor_scores],
        command = 'exec python3 "$@"',
        arguments = [args],
        use_default_shell_env = True,
        mnemonic = "ScoreEditor",
        progress_message = "Assembling the score editor",
    )
    return out

# Century Schoolbook, as in the scores. They use LilyPond's C059, whose license doesn't
# allow for websites. This is the same design, and comes with LilyPond too.
_FONTS = ["texgyreschola-regular.otf", "texgyreschola-italic.otf"]

def _score_site_impl(ctx):
    info = _merge(ctx.attr.scores)
    usul_images = _usul_images(ctx, info)
    editor = _editor(ctx, info)
    fonts = [file for file in info.lilypond_files.to_list() if file.basename in _FONTS]
    if len(fonts) != len(_FONTS):
        fail("LilyPond should come with %s, but has %s" % (_FONTS, fonts))
    page_files = [ctx.file._script, ctx.file._names, ctx.file._texts, ctx.file._notation, usul_images] + ctx.files._page_files
    out = ctx.actions.declare_directory(ctx.label.name)
    args = ctx.actions.args()
    args.add_all([editor], expand_directories = False)
    args.add(ctx.file._script)
    args.add_all([out], expand_directories = False)
    args.add_all([ctx.file._names, ctx.file._texts, ctx.file._notation])
    args.add_all([usul_images], expand_directories = False)
    args.add_all(ctx.files.scores)
    args.add_all(info.images)
    args.add_all(fonts)
    ctx.actions.run_shell(
        outputs = [out],
        inputs = depset(
            ctx.files.scores + page_files + fonts + [editor],
            transitive = [info.images],
        ),
        command = 'editor=$1; shift; python3 "$@" && cp -RL "$editor" "$2/editor"',
        arguments = [args],
        use_default_shell_env = True,
        mnemonic = "ScoreSite",
        progress_message = "Assembling website %{output}",
    )
    return DefaultInfo(files = depset([out]))

score_site = rule(
    doc = "Collects PDFs, an index page linking to them and a page of usuls in one folder.",
    implementation = _score_site_impl,
    attrs = {
        "scores": attr.label_list(
            doc = "The :scores target of each folder.",
            allow_files = [".ly", ".pdf"],
            aspects = [_first_line_aspect],
        ),
        "_script": attr.label(
            default = "//site:make_index.py",
            allow_single_file = True,
        ),
        "_names": attr.label(
            default = "//lib:makam-names.ily",
            allow_single_file = True,
        ),
        "_texts": attr.label(
            default = "//lib:makam-text.ily",
            allow_single_file = True,
        ),
        "_notation": attr.label(
            default = "//lib:usul-notation.ily",
            allow_single_file = True,
        ),
        "_usuls": attr.label(
            default = "//site:usuls.py",
            allow_single_file = True,
        ),
        "_editor_page": attr.label(default = "//editor:page"),
        "_editor_script": attr.label(
            default = "//editor:make_site.py",
            allow_single_file = True,
        ),
        "_editor_scores": attr.label(
            doc = "What make_site.py imports.",
            default = "//editor:scores.py",
            allow_single_file = True,
        ),
        "_engine": attr.label(default = "@lilypond_wasm//:files"),
        "_engine_files": attr.label_list(
            default = [
                "@lilypond_wasm_loader//file",
                "@lilypond_wasm_program//file",
                "@lilypond_wasm_data//file",
            ],
        ),
        "_page_files": attr.label_list(
            doc = "Files that make_index.py expects next to it.",
            default = ["//site:common.css", "//site:usuls.html", "//site:usuls.py"],
            allow_files = True,
        ),
    },
)
