# Pattern matching characters that display no visible glyph: spaces of every
# kind (including no-break spaces, which `trimws()` leaves), line ends, and
# Unicode control and format characters (such as zero-width spaces).
.blank_chars <- "[\\s\\p{Z}\\p{Cc}\\p{Cf}]"

# Test whether each element of a character vector contains no visible
# characters (empty, or only blank characters).
#
# @param x A character vector without missing values.
# @returns A logical vector.
# @keywords internal
.is_blank_string <- function(x) {
  !nzchar(.trim_blank(x))
}

# Remove leading and trailing invisible/blank characters from strings.
#
# @param x A character vector.
# @returns `x`, with leading and trailing blank characters removed from each
#   element.
# @keywords internal
.trim_blank <- function(x) {
  gsub(sprintf("^%s+|%s+$", .blank_chars, .blank_chars), "", x, perl = TRUE)
}

# Format a finite number with `.` as decimal mark and no scientific notation
# or trailing fractional zeros, independent of `options(OutDec)`.
#
# @param x A single finite numeric value.
# @returns A single formatted numeric string.
# @keywords internal
.format_number <- function(x) {
  if (x == 0) {
    return("0")
  }
  s <- format(x, scientific = FALSE, trim = TRUE, decimal.mark = ".", digits = 12L, drop0trailing = TRUE)
  s <- sub(",", ".", s, fixed = TRUE)
  if (grepl("\\.", s)) {
    s <- sub("0+$", "", s)
    s <- sub("\\.$", "", s)
  }
  s
}
