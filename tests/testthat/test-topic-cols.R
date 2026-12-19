test_that("validate_topic_cols defaults to an empty character vector when NULL", {
  d <- data.frame(a = 1)
  expect_identical(validate_topic_cols(d, NULL), character(0))
})

test_that("validate_topic_cols errors on a non-character or missing topic_cols", {
  d <- data.frame(a = 1)
  expect_error(
    validate_topic_cols(d, 1),
    regexp = "must be a character vector",
    class = "topictable_error_topic_cols"
  )
  expect_error(
    validate_topic_cols(d, c("a", NA_character_)),
    regexp = "must be a character vector",
    class = "topictable_error_topic_cols"
  )
  expect_error(
    validate_topic_cols(d, c("a", "a")),
    regexp = "more than once: 'a'",
    class = "topictable_error_topic_cols"
  )
})

test_that("validate_topic_cols errors when x is not a data.frame", {
  expect_error(
    validate_topic_cols("not a data.frame", "a"),
    regexp = "`x` must be a data.frame",
    class = "topictable_error_data_frame"
  )
})

test_that("validate_topic_cols errors when a named column is missing", {
  d <- data.frame(a = 1)
  expect_error(
    validate_topic_cols(d, "b"),
    regexp = "not present in `x`.*'b'",
    class = "topictable_error_topic_cols"
  )
})

test_that("validate_topic_cols errors when the table is not sorted by topic_cols", {
  d <- data.frame(subject = c("S2", "S1"), value = 1:2)
  expect_error(
    validate_topic_cols(d, "subject"),
    regexp = "not sorted by `topic_cols`",
    class = "topictable_error_topic_cols_unsorted"
  )
})

test_that("validate_topic_cols accepts a sorted table and passes topic_cols through", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  expect_identical(validate_topic_cols(d, "subject"), "subject")
})

test_that("validate_topic_cols accepts an empty (0-row) table", {
  d <- data.frame(subject = character(0), value = numeric(0))
  expect_identical(validate_topic_cols(d, "subject"), "subject")
})

test_that("topic_group_changes flags only row 1 with no topic_cols", {
  d <- data.frame(x = 1:3)
  out <- topic_group_changes(d, character(0))
  expect_identical(dim(out), c(3L, 0L))
})

test_that("topic_group_changes: single level, only flags actual changes", {
  d <- data.frame(subject = c("S1", "S1", "S1", "S2", "S2"))
  out <- topic_group_changes(d, "subject")
  expect_identical(out[, 1], c(TRUE, FALSE, FALSE, TRUE, FALSE))
})

test_that("topic_group_changes: an outer-level change forces the inner level to change too", {
  d <- data.frame(
    subject = c("S1", "S1", "S2", "S2"),
    analyte = c("X", "X", "X", "X") # same analyte throughout
  )
  out <- topic_group_changes(d, c("subject", "analyte"))
  expect_identical(out[, 1], c(TRUE, FALSE, TRUE, FALSE)) # subject
  expect_identical(out[, 2], c(TRUE, FALSE, TRUE, FALSE)) # analyte re-flagged when subject changes
})

test_that("topic_group_changes: an inner-level change alone doesn't flag the outer level", {
  d <- data.frame(
    subject = c("S1", "S1", "S1"),
    analyte = c("X", "Y", "Y")
  )
  out <- topic_group_changes(d, c("subject", "analyte"))
  expect_identical(out[, 1], c(TRUE, FALSE, FALSE)) # subject never changes after row 1
  expect_identical(out[, 2], c(TRUE, TRUE, FALSE))  # analyte changes at row 2
})

test_that("topic_group_changes: a missing value is a value, and rows that both lack it are one group", {
  d <- data.frame(subject = c("S1", NA, NA, "", ""))
  out <- topic_group_changes(d, "subject")
  # An empty string is not a missing value.
  expect_identical(out[, 1], c(TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_identical(topic_group_changes(data.frame(subject = c(NA, NA)), "subject")[, 1], c(TRUE, FALSE))
})

test_that("topic_group_changes treats NaN and NA in a numeric topic column as one missing group", {
  d <- data.frame(g = c(1, NaN, NA), v = 1:3)
  expect_identical(topic_group_changes(d, "g")[, 1], c(TRUE, TRUE, FALSE))
  expect_identical(topic_group_changes(data.frame(g = c(NaN, NA)), "g")[, 1], c(TRUE, FALSE))
  expect_identical(topic_group_changes(data.frame(g = c(NA, NaN)), "g")[, 1], c(TRUE, FALSE))
  expect_identical(topic_group_changes(data.frame(g = c(NaN, NaN, 1)), "g")[, 1], c(TRUE, FALSE, TRUE))
})

test_that("topic_group_changes: one row starts a group at every level, and no rows give no rows", {
  expect_identical(
    topic_group_changes(data.frame(subject = "S1", analyte = "X"), c("subject", "analyte")),
    matrix(TRUE, nrow = 1, ncol = 2)
  )
  expect_identical(
    dim(topic_group_changes(data.frame(subject = character(0)), "subject")),
    c(0L, 1L)
  )
})

test_that("topic_table validates topic_cols and stores them", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  tbl <- topic_table(d, topic_cols = "subject")
  expect_identical(tbl$topic_cols, "subject")
})

test_that("topic_table defaults topic_cols to empty when absent", {
  tbl <- topic_table(data.frame(a = 1))
  expect_identical(tbl$topic_cols, character(0))
})

test_that("topic_table surfaces an unsorted-table error", {
  d <- data.frame(subject = c("S2", "S1"), value = 1:2)
  expect_error(
    topic_table(d, topic_cols = "subject"),
    regexp = "not sorted by `topic_cols`",
    class = "topictable_error_topic_cols_unsorted"
  )
})
