# Helpers shared by the vignettes: they cut excerpts out of the Typst source
# that topic_table() writes. Each stops when a pattern matches nothing, so a
# renamed Typst helper fails the vignette build instead of showing an empty
# excerpt.

show_typst <- function(lines) {
  cat("\n```typst\n", paste(lines, collapse = "\n"), "\n```\n", sep = "")
}

must_grep <- function(pattern, lines) {
  hits <- grep(pattern, lines, value = TRUE)
  if (length(hits) == 0L) {
    stop("no line of the Typst output matches ", pattern, call. = FALSE)
  }
  hits
}

typst_block <- function(lines, start_pattern, end_line) {
  start <- grep(start_pattern, lines)
  if (length(start) == 0L) {
    stop("no line of the Typst output matches ", start_pattern, call. = FALSE)
  }
  start <- start[[1L]]
  rel_end <- match(end_line, lines[seq.int(start, length(lines))])
  if (is.na(rel_end)) {
    stop("the block starting at ", start_pattern, " is not closed", call. = FALSE)
  }
  lines[seq.int(start, start + rel_end - 1L)]
}

typst_call <- function(tt) {
  lines <- format(tt)
  start <- grep("^#topictable-topic-guard\\(", lines)
  if (length(start) != 1L) {
    stop("expected one topic guard call, found ", length(start), call. = FALSE)
  }
  lines[seq.int(start, length(lines))]
}

typst_excerpt <- function(tt, patterns = character(0), include_table = TRUE) {
  lines <- format(tt)
  parts <- list()
  for (pat in patterns) {
    parts[[length(parts) + 1L]] <- trimws(must_grep(pat, lines))
  }
  if (include_table) {
    parts[[length(parts) + 1L]] <- sub("^  ", "", typst_block(lines, "^  table\\($", "  )"))
  }
  out <- parts[[1L]]
  for (k in seq_along(parts)[-1L]) {
    out <- c(out, "// ...", parts[[k]])
  }
  out
}
