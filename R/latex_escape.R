# LaTeX text for each character that LaTeX does not show as itself, in the
# order they are replaced: the backslash first goes to a control character, so
# that the backslashes of the other replacements are left alone, and the
# braces before the replacements that have braces.
.latex_specials <- c(
  "\\" = "\001",
  "{" = "\\{",
  "}" = "\\}",
  "\001" = "\\textbackslash{}",
  "&" = "\\&",
  "%" = "\\%",
  "$" = "\\$",
  "#" = "\\#",
  "_" = "\\_",
  "~" = "\\textasciitilde{}",
  "^" = "\\textasciicircum{}",
  "<" = "\\textless{}",
  ">" = "\\textgreater{}",
  "|" = "\\textbar{}",
  "\"" = "\\textquotedbl{}",
  "'" = "\\textquotesingle{}",
  "`" = "\\textasciigrave{}",
  "[" = "{[}",
  "]" = "{]}"
)

#' Escape text for LaTeX
#'
#' Escapes the characters that have a meaning in LaTeX, so that a text renders
#' as the characters it is made of: a `%` does not start a comment, `--` stays
#' two hyphens, quotes stay straight, and a `[` or `*` at the start of a table
#' row is not read as an argument of the line end before it.
#' [topic_table()] does this for every cell it writes as LaTeX, except those of
#' `raw_cols`.
#'
#' As in [typst_escape()], a line end, with the spaces and line ends around
#' it, is written as one space. Other characters, such as accented letters and
#' Greek, are left as they are: whether they can be shown depends on the LaTeX
#' engine and the font of the document.
#'
#' @param x A character vector.
#' @returns `x` with each special character escaped, and each line end made a
#'   space.
#' @examples
#' latex_escape(c("50% of A&B", "x_1^2", "[1] a--b"))
#' @export
latex_escape <- function(x) {
  if (!is.character(x)) {
    topictable_abort("`x` must be a character vector.", "latex_escape")
  }
  x <- gsub("[ \t]*[\r\n][ \t\r\n]*", " ", x)
  for (ch in names(.latex_specials)) {
    x <- gsub(ch, .latex_specials[[ch]], x, fixed = TRUE)
  }
  x <- gsub("([-,])(?=\\1)", "\\1{}", x, perl = TRUE)
  sub("^([ \t]*)\\*", "\\1{*}", x)
}
