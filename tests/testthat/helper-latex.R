# Compile LaTeX lines with pdflatex as often as the log asks for a rerun, at
# most `max_runs` times.
#
# @returns A list of `pages` (the text of each page), `runs`, `log`, `aux` and
#   `files` (the names of the files LaTeX left).
compile_latex <- function(lines, max_runs = 5L) {
  dir <- tempfile("latex")
  dir.create(dir)
  old <- setwd(dir)
  on.exit({
    setwd(old)
    unlink(dir, recursive = TRUE)
  })
  writeLines(c("\\documentclass{article}", topic_table_latex_preamble(), "\\begin{document}", lines, "\\end{document}"), "t.tex")
  for (run in seq_len(max_runs)) {
    system2("pdflatex", c("-interaction=nonstopmode", "t.tex"), stdout = FALSE, stderr = FALSE)
    log <- readLines("t.log", warn = FALSE, encoding = "latin1")
    if (!any(grepl("Rerun to get", log, useBytes = TRUE))) {
      break
    }
  }
  list(pages = pdftools::pdf_text("t.pdf"), runs = run, log = log, aux = readLines("t.aux"), files = list.files())
}

# Skip where LaTeX or a package a table needs is missing. The CI job that
# installs them sets TOPICTABLE_LATEX=true, so that it cannot pass by skipping.
skip_latex_tests <- function() {
  skip_on_cran()
  needed <- c("longtable.sty", "multirow.sty", "zref-abspage.sty", "colortbl.sty", "xcolor.sty")
  found <- nzchar(Sys.which("pdflatex")) && requireNamespace("pdftools", quietly = TRUE) &&
    length(suppressWarnings(system2("kpsewhich", needed, stdout = TRUE))) == length(needed)
  if (!found && identical(Sys.getenv("TOPICTABLE_LATEX"), "true")) {
    stop("TOPICTABLE_LATEX is set, but LaTeX, one of its packages, or pdftools is missing.")
  }
  skip_if_not(found, "LaTeX with the needed packages is not available")
}
