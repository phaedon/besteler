"""Rules for engraving a folder of scores and publishing them as a website."""

load("@rules_lilypond//lilypond:defs.bzl", "lilypond_pdf")

def score_folder():
    """Makes one PDF target per .ly file here, plus :scores for the website."""
    sources = native.glob(["*.ly"])
    names = [source.removesuffix(".ly") for source in sources]
    for name in names:
        lilypond_pdf(
            name = name,
            srcs = [name + ".ly"],
            deps = ["//lib"],
        )
    native.filegroup(
        name = "scores",
        srcs = sources + names,
        visibility = ["//:__pkg__"],
    )

def _score_site_impl(ctx):
    out = ctx.actions.declare_directory(ctx.label.name)
    args = ctx.actions.args()
    args.add(ctx.file._script)
    args.add_all([out], expand_directories = False)
    args.add(ctx.file._texts)
    args.add_all(ctx.files.scores)
    ctx.actions.run_shell(
        outputs = [out],
        inputs = ctx.files.scores + [ctx.file._script, ctx.file._texts],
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
