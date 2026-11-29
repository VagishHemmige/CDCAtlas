# Pipeline diagram for the README and the "Extrapolation to tracts" article
# (#191).
#
# Renders data-raw/pipeline-diagram.dot to man/figures/pipeline.svg with
# Graphviz's `dot` program. Graphviz is a system program, not an R package:
# install it from https://graphviz.org/download/ (on Windows, tick "add to
# PATH" in the installer). Nothing is downloaded and no package code runs.
#
# Run from the package root after changing the .dot file, or after changing
# an option or default it shows:
#   source("data-raw/pipeline-diagram.R")
# The README and the article show the committed SVG; neither runs this.

dot <- Sys.which("dot")
if (!nzchar(dot)) {
  stop("Graphviz's `dot` program isn't on the PATH.", call. = FALSE)
}

status <- system2(
  dot,
  c("-Tsvg", "data-raw/pipeline-diagram.dot", "-o", "man/figures/pipeline.svg")
)
if (status != 0) {
  stop("`dot` failed with status ", status, ".", call. = FALSE)
}

# Graphviz writes its version into the SVG; keep it, so a later re-render
# shows in the diff whether the version changed.
message("Wrote man/figures/pipeline.svg")
