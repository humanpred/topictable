# The characters that start a construct of Typst markup, wherever they stand
# in a text (the markup table of the Typst 0.15 syntax reference, and the
# shorthands of its symbols reference):
#
# * `\` escapes and line breaks; `*` strong; `_` emphasis; `` ` `` raw text;
#   `$` math; `#` code; `@` references; `<` and `>` labels; `[` and `]`
#   content blocks;
# * `/` comments (`//`, `/* */`) and term lists (`/ Term: text`), and with
#   it the `//` of a URL, which Typst would otherwise turn into a link;
# * `=` headings, `-` bullet lists and `+` numbered lists, at the start of a
#   line or of a cell;
# * `-` also the shorthands `--`, `---` and `-?`, and a minus sign (U+2212)
#   before a digit; `~` a no-break space; `'` and `"` typographic quotes;
#   `^` Pandoc superscript (`^x^`), which `\^` keeps literal in both Pandoc
#   and Typst (verified against Typst 0.15.1).
#
# Each is also a character Pandoc's markdown lets a backslash escape. Order
# matters: the backslash must be escaped first, so that the backslashes
# introduced by escaping the other characters are not themselves re-escaped.
.typst_specials <- c(
  "\\", "*", "_", "#", "@", "$", "<", ">", "`", "[", "]", "/", "=", "-", "+", "~", "'", "\"", "^"
)

#' Escape Typst/Pandoc-markdown-significant characters
#'
#' Backslash-escapes every character that starts a construct of Typst markup
#' or Pandoc markdown -- ``* _ # @ $ < > \ ` [ ] / = - + ~ ' " ^`` -- a
#' leading colon (`:` after optional spaces/tabs, so a caption starting
#' `:::` or `: ` does not open/close a Quarto div or start a table caption),
#' and a period that is next to another one or ends a word (the `...` of an
#' ellipsis, and the `1.` of a numbered list), so that a text renders as the
#' characters it is made of: a `//` does not start a comment that swallows
#' the rest of a cell, a leading `-` is not a bullet, `-1.5` keeps its
#' hyphen-minus, `m^2^` is not superscript, and quotes stay straight.
#'
#' Whitespace is the exception: Typst markup, like markdown, shows a run of
#' spaces as one space. A line end, with the spaces and line ends around it,
#' is written as one space as well, so that a blank line in a text is not a
#' paragraph break, which would end the bold text of a column header or of a
#' heading line in the middle (an "unclosed delimiter" to Typst).
#'
#' The same escapes work where the text is embedded in surrounding
#' Quarto/Pandoc markdown (such as captions) or handed to Typst source
#' directly. Verified against Quarto 1.9.37 + Typst 0.14.2 and
#' Quarto 1.10.20 + Typst 0.15.1.
#'
#' @param x A character vector.
#' @returns `x` with each special character backslash-escaped, and each line
#'   end made a space.
#' @examples
#' typst_escape(c("a*b_c", "1. item", "wait...", "a\n\nb"))
#' @export
typst_escape <- function(x) {
  if (!is.character(x)) {
    topictable_abort("`x` must be a character vector.", "typst_escape")
  }
  x <- gsub("[ \t]*[\r\n][ \t\r\n]*", " ", x)
  for (ch in .typst_specials) {
    x <- gsub(ch, paste0("\\", ch), x, fixed = TRUE)
  }
  x <- gsub("\\.(?=[.[:space:]]|$)|(?<=\\.)\\.", "\\\\.", x, perl = TRUE)
  sub("^([ \t]*):", "\\1\\\\:", x)
}

#' Escape character and factor columns of a data frame for Typst
#'
#' Applies [typst_escape()] to every character column and to the levels of
#' every factor column of a data frame. Other columns are left as they are.
#' (Note that [topic_table()] escapes each cell's text after formatting it
#' instead, as a number has a `-` and a date two.)
#'
#' @param x A data.frame.
#' @returns `x` with its character and factor columns escaped for Typst.
#' @examples
#' d <- data.frame(chr = "a*b", fct = factor("a_b"), num = 1.5)
#' typst_escape_df(d)
#' @export
typst_escape_df <- function(x) {
  if (!is.data.frame(x)) {
    topictable_abort("`x` must be a data.frame.", "data_frame")
  }
  for (i in seq_along(x)) {
    if (is.character(x[[i]])) {
      x[[i]] <- typst_escape(x[[i]])
    } else if (is.factor(x[[i]])) {
      levels(x[[i]]) <- typst_escape(levels(x[[i]]))
    }
  }
  x
}
