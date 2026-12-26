# HTML text for each character that has a meaning in HTML, in the order they are
# replaced: the ampersand first, because the others have one.
.html_specials <- c("&" = "&amp;", "<" = "&lt;", ">" = "&gt;", "\"" = "&quot;", "'" = "&#39;")

#' Escape text for HTML
#'
#' Escapes the characters that have a meaning in HTML, so that a text renders
#' as the characters it is made of. [topic_table()] does this for every cell it
#' writes as HTML, except those of `raw_cols`.
#'
#' As in [typst_escape()], a line end, with the spaces and line ends around
#' it, is written as one space.
#'
#' @param x A character vector.
#' @returns `x` with each special character escaped, and each line end made a
#'   space.
#' @examples
#' html_escape(c("AUC < 5 & Cmax > 2", "<b>not bold</b>"))
#' @export
html_escape <- function(x) {
  if (!is.character(x)) {
    topictable_abort("`x` must be a character vector.", "html_escape")
  }
  x <- gsub("[ \t]*[\r\n][ \t\r\n]*", " ", x)
  for (ch in names(.html_specials)) {
    x <- gsub(ch, .html_specials[[ch]], x, fixed = TRUE)
  }
  x
}
