"""Rules for engraving a folder of scores and publishing them as a website."""

load("@rules_lilypond//lilypond:defs.bzl", "lilypond_pdf")
load("@rules_lilypond//lilypond/private:provider.bzl", "LilyPondProvider")

FirstLineInfo = provider(
    doc = "Images of the first line of scores.",
    fields = {"images": "A depset of .preview.svg files."},
)

def _first_line_aspect_impl(target, ctx):
    attr = ctx.rule.attr
    if ctx.rule.kind != "lilypond_pdf":
        return FirstLineInfo(images = depset(transitive = [
            src[FirstLineInfo].images
            for src in getattr(attr, "srcs", [])
            if FirstLineInfo in src
        ]))

    # One image per score is enough.
    if target.label.name.endswith("_a4"):
        return FirstLineInfo(images = depset())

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
            inputs = depset([src, ctx.file._settings], transitive = [dep[LilyPondProvider].includes for dep in attr.deps]),
            # The same LilyPond that makes the PDF.
            executable = attr._lilypond[DefaultInfo].files_to_run,
            arguments = [args],
            env = {"HOME": "/tmp"},
            mnemonic = "LilyPondFirstLine",
            progress_message = "Rendering first line %{output}",
        )
        images.append(image)
    return FirstLineInfo(images = depset(images))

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

def _score_site_impl(ctx):
    out = ctx.actions.declare_directory(ctx.label.name)
    args = ctx.actions.args()
    args.add(ctx.file._script)
    args.add_all([out], expand_directories = False)
    args.add(ctx.file._texts)
    images = depset(transitive = [s[FirstLineInfo].images for s in ctx.attr.scores])
    args.add_all(ctx.files.scores)
    args.add_all(images)
    ctx.actions.run_shell(
        outputs = [out],
        inputs = depset(
            ctx.files.scores + [ctx.file._script, ctx.file._texts],
            transitive = [images],
        ),
        command = 'exec python3 "$@"',
        arguments = [args],
        use_default_shell_env = True,
        mnemonic = "ScoreSite",
        progress_message = "Assembling website %{output}",
    )
    return DefaultInfo(files = depset([out]))

score_site = rule(
    doc = "Collects PDFs and an index page linking to them in one folder.",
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
        "_texts": attr.label(
            default = "//lib:makam-text.ily",
            allow_single_file = True,
        ),
    },
)
