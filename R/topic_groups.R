# Validate `topic_cols` against a single data.frame: every named column must
# exist in `x`, and (when `check_sorted` is `TRUE`) `x` must already be
# sorted by `topic_cols`.
#
# @param x A data.frame.
# @param topic_cols A character vector of column names (outer to inner), or
#   `NULL` (treated as `character(0)`).
# @param check_sorted Whether to check that `x` is sorted by `topic_cols`.
# @returns A validated character vector of column names.
# @keywords internal
validate_topic_cols <- function(x, topic_cols, check_sorted = TRUE) {
  if (!is.data.frame(x)) {
    topictable_abort("`x` must be a data.frame.", "data_frame")
  }
  if (is.null(topic_cols)) {
    return(character(0))
  }
  if (!is.character(topic_cols) || anyNA(topic_cols)) {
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
    if (check_sorted && nrow(x) > 0) {
      ord <- do.call(order, unname(as.list(x[topic_cols])))
      if (!identical(ord, seq_len(nrow(x)))) {
        topictable_abort(
          sprintf(
            "`x` is not sorted by `topic_cols` (%s); sort the data before calling `topic_table()`.",
            paste(topic_cols, collapse = ", ")
          ),
          "topic_cols_unsorted"
        )
      }
    }
  }
  topic_cols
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
    col <- x[[topic_cols[[lvl]]]]
    val <- as.character(col)
    missing_val <- is.na(col)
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
