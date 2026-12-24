# Validate `topic_cols` against a single data.frame: every named column must
# exist in `x`, and each topic group (a distinct combination of the first `k`
# topic columns, outer to inner) must form a single contiguous run of rows.
#
# @param x A data.frame.
# @param topic_cols A character vector of column names (outer to inner), or
#   `NULL` (treated as `character(0)`).
# @returns A validated character vector of column names.
# @keywords internal
validate_topic_cols <- function(x, topic_cols) {
  if (!is.data.frame(x)) {
    topictable_abort("`x` must be a data.frame.", "data_frame")
  }
  if (is.null(topic_cols)) {
    return(character(0))
  }
  if (!is.character(topic_cols)) {
    topictable_abort(
      paste(
        "`topic_cols` must be a character vector without missing values (or NULL).",
        "R matches an argument named `topic` to `topic_cols`: give topic options as `topic_layout = ` and so on, or in `options = topictable_options(topic = )`."
      ),
      "topic_cols"
    )
  }
  if (anyNA(topic_cols)) {
    topictable_abort("`topic_cols` must be a character vector without missing values (or NULL).", "topic_cols")
  }
  if (anyDuplicated(topic_cols)) {
    dup <- unique(topic_cols[duplicated(topic_cols)])
    topictable_abort(
      sprintf("`topic_cols` names column(s) more than once: %s", paste(sQuote(dup), collapse = ", ")),
      "topic_cols"
    )
  }
  if (length(topic_cols) > 0) {
    missing_cols <- setdiff(topic_cols, names(x))
    if (length(missing_cols) > 0) {
      topictable_abort(
        sprintf(
          "`topic_cols` names column(s) not present in `x`: %s",
          paste(sQuote(missing_cols), collapse = ", ")
        ),
        "topic_cols"
      )
    }
    if (nrow(x) > 1) {
      changes <- topic_group_changes(x, topic_cols)
      keys <- lapply(unname(topic_cols), function(cn) topic_col_key(x[[cn]]))
      for (lvl in seq_along(topic_cols)) {
        starts <- which(changes[, lvl])
        if (length(starts) <= 1L) {
          next
        }
        dup <- if (lvl == 1L) {
          anyDuplicated(keys[[1L]][starts])
        } else {
          run_keys <- lapply(keys[seq_len(lvl)], `[`, starts)
          anyDuplicated(do.call(mapply, c(list(FUN = list, SIMPLIFY = FALSE, USE.NAMES = FALSE), run_keys)))
        }
        if (dup > 0L) {
          row <- starts[[dup]]
          lvl_cols <- topic_cols[seq_len(lvl)]
          vals <- vapply(lvl_cols, function(cn) format_topic_value(x[[cn]], row), character(1))
          topictable_abort(
            sprintf(
              "`x` has rows of one topic group in separate runs (%s); put each group's rows together before calling `topic_table()`.",
              paste(sprintf("%s = %s", lvl_cols, vals), collapse = ", ")
            ),
            "topic_cols_split"
          )
        }
      }
    }
  }
  topic_cols
}

# Canonical character key for a single topic column, matching the grouping in
# `topic_group_changes()`: every missing value (`NA` and `NaN`) maps to
# `NA_character_`, while non-missing values (including `""` and `"NA"`) keep
# their `as.character()` representation.
#
# @param col A column vector from a data.frame.
# @returns A character vector of the same length as `col`.
# @keywords internal
topic_col_key <- function(col) {
  val <- as.character(col)
  val[is.na(col)] <- NA_character_
  val
}

# Format one topic column value for a split-group error message.
#
# @param col A column vector from a data.frame.
# @param i A single row index.
# @returns A single formatted string (`NA` for missing, unquoted for numeric
#   and logical values, double-quoted otherwise).
# @keywords internal
format_topic_value <- function(col, i) {
  if (is.na(col[i])) {
    "NA"
  } else if (is.numeric(col) || is.logical(col)) {
    as.character(col[i])
  } else {
    encodeString(as.character(col[i]), quote = "\"")
  }
}

# Which rows need a new topic-group header emitted, at each topic level.
# Standard "control break" report logic: a level's header is (re-)emitted at
# a row when its own value differs from the previous row, or when any
# higher (outer) level's header was (re-)emitted at that row -- entering a
# new outer group always starts a new inner group too, even if the inner
# value happens to repeat. A missing value is a value like any other:
# consecutive rows that both lack it are one group.
#
# @param x A data.frame.
# @param topic_cols Character vector of column names, outer to inner.
# @returns A logical matrix, `nrow(x)` by `length(topic_cols)`.
# @keywords internal
topic_group_changes <- function(x, topic_cols) {
  n <- nrow(x)
  changed <- matrix(FALSE, nrow = n, ncol = length(topic_cols))
  above <- rep(FALSE, n) # no outer level above the first; its own row-1 TRUE (below) starts the cascade
  for (lvl in seq_along(topic_cols)) {
    val <- topic_col_key(x[[topic_cols[[lvl]]]])
    missing_val <- is.na(val)
    val[missing_val] <- ""
    own <- rep(TRUE, n) # row 1 always starts a group
    if (n > 1) {
      own[-1] <- val[-1] != val[-n] | missing_val[-1] != missing_val[-n]
    }
    this_level <- own | above
    changed[, lvl] <- this_level
    above <- this_level
  }
  changed
}

# Which topic columns are, or can be, in the heading line. A table has to keep a
# column, so one whose every column is a topic column keeps the innermost.
#
# @param layout The layout of each topic column.
# @param n_row,n_data The number of rows, and of columns that are not topics.
# @returns A list of `auto`, whether the output chooses how many are there, and
#   `n_head`, how many of the outermost are, or at most can be, there.
# @keywords internal
.topic_forms <- function(layout, n_row, n_data) {
  most <- length(layout) - (n_data == 0L)
  auto <- n_row > 0L && any(layout == "auto") && most > 0L
  list(auto = auto, n_head = if (auto) most else sum(layout == "header"))
}
