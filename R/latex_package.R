#' LaTeX preamble for topic tables
#'
#' A [topic_table()] written as LaTeX needs the LaTeX package
#' [topiclongtable](https://ctan.org/pkg/topiclongtable) in a version that is
#' newer than the one on CTAN, so topictable includes it. A table printed in an
#' R Markdown or Quarto document with LaTeX or PDF output adds these lines to
#' the document by itself. For a LaTeX document written in another way, put
#' them before its `\begin{document}`.
#'
#' The lines hold the package itself, in a `filecontents` environment. LaTeX
#' writes it as `topiclongtable.sty` next to the document, unless a file of
#' that name is there already; an older version there is an error that says to
#' delete it. The lines also load the packages it needs:
#' `colortbl`, `longtable`, `multirow`, `xcolor` and `zref`, which TeX
#' distributions include. LaTeX from October 2019 or later is needed.
#'
#' @returns A character vector of LaTeX source lines.
#' @examples
#' tbl <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
#' document <- c(
#'   "\\documentclass{article}",
#'   topic_table_latex_preamble(),
#'   "\\begin{document}",
#'   format(tbl, output = "latex"),
#'   "\\end{document}"
#' )
#' tail(document)
#' @export
topic_table_latex_preamble <- function() {
  deps <- .latex_dependencies()
  unlist(lapply(deps, function(dep) c(sprintf("\\usepackage{%s}", dep$name), dep$extra_lines)), use.names = FALSE)
}

# The LaTeX packages a table needs, in the form in which rmarkdown and Quarto
# take them from the metadata of a knitted document
# (`rmarkdown::latex_dependency()`): both write `\usepackage{<name>}`, then the
# extra lines, into the preamble, once for each distinct dependency.
#
# `nosearch` makes LaTeX look for topiclongtable.sty only next to the document,
# so that an older one in the TeX distribution is not used, and one the user
# put next to the document is not overwritten. An older LaTeX font encoding
# (OT1) has no straight double quote, so there `\textquotedbl` is `"`.
#
# @returns A list of `"latex_dependency"` objects.
# @keywords internal
.latex_dependencies <- function() {
  sty <- readLines(system.file("tex", "topiclongtable.sty", package = "topictable", mustWork = TRUE))
  date <- sub(".*\\{([0-9/]{10})\\}.*", "\\1", grep("^\\\\ProvidesExplPackage", sty, value = TRUE))
  list(
    .latex_dependency("xcolor"),
    .latex_dependency("colortbl"),
    .latex_dependency("longtable", c(
      "\\begin{filecontents}[nosearch,noheader]{topiclongtable.sty}",
      sty,
      "\\end{filecontents}",
      "\\usepackage{topiclongtable}",
      "\\makeatletter",
      sprintf("\\@ifpackagelater{topiclongtable}{%s}{}{\\PackageError{topictable}{%s}{%s}}", date,
        "The file topiclongtable.sty next to this document is too old",
        "Delete that file and compile again; topictable writes its own."),
      "\\makeatother",
      "\\DeclareTextCommandDefault{\\textquotedbl}{\"}"
    ))
  )
}

.latex_dependency <- function(name, extra_lines = NULL) {
  structure(list(name = name, options = NULL, extra_lines = extra_lines), class = "latex_dependency")
}
