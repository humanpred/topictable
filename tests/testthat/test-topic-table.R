test_that("topic_table returns a validated topic_table object", {
  d <- data.frame(
    Part = c("A", "A", "B"),
    Subject = c("S1", "S1", "S2"),
    Parameter = c("Cmax", "Tmax", "Cmax"),
    Value = c(1.5, 2.5, 3.5)
  )
  tbl <- topic_table(
    d,
    topic_cols = c("Part", "Subject"),
    caption = "PK parameters",
    topic_labels = TRUE,
    topic_layout = c(Part = "header", Subject = "column"),
    topic_continued = "(cont.)",
    topic_rules = TRUE,
    align = c(Parameter = "left", Value = "right"),
    widths = c(Parameter = "3cm", Value = "auto"),
    header_cols = 1,
    raw_cols = "Parameter"
  )
  expect_s3_class(tbl, "topic_table")
  expect_identical(tbl$x, d)
  expect_identical(tbl$topic_cols, c("Part", "Subject"))
  expect_identical(tbl$caption, "PK parameters")
  expect_identical(tbl$topic_labels, TRUE)
  expect_identical(tbl$topic_layout, c("header", "column"))
  expect_identical(tbl$topic_continued, "(cont.)")
  expect_identical(tbl$topic_rules, TRUE)
  expect_identical(tbl$topic_keep, TRUE)
  expect_identical(tbl$align, c("left", "right"))
  expect_identical(tbl$widths, c("3cm", "auto"))
  expect_identical(tbl$header_cols, 1L)
  expect_identical(tbl$raw_cols, "Parameter")
  expect_identical(topic_table(d)$topic_rules, FALSE)
})

test_that("format, as.character, print, and knit_print methods produce the Typst source and fenced block", {
  d <- data.frame(
    Subject = c("S1", "S1", "S2"),
    Time = c(0, 1, 0),
    Value = c(1.5, 2.5, 3.5)
  )
  tbl <- topic_table(d, topic_cols = "Subject", caption = "Listing")
  parts <- .typst_table_parts(tbl)
  lines <- format(tbl)
  expect_identical(lines, c(parts$defs, parts$call))
  expect_identical(as.character(tbl), paste(lines, collapse = "\n"))
  printed <- capture.output(ret <- print(tbl))
  expect_identical(ret, tbl)
  expect_identical(printed, lines)
  knitted <- knitr::knit_print(tbl)
  expect_s3_class(knitted, "knit_asis")
  expect_identical(strsplit(unclass(knitted), "\n", fixed = TRUE)[[1]], c("```{=typst}", lines, "```"))
})

test_that("topic_table validates every argument at creation time with topictable_error classes", {
  d <- data.frame(Subject = c("S1", "S2"), Value = 1:2)
  expect_error(topic_table(list(a = 1)), class = "topictable_error_data_frame")
  expect_error(topic_table(d, topic_cols = 1), class = "topictable_error_topic_cols")
  expect_error(topic_table(d, topic_cols = "Missing"), class = "topictable_error_topic_cols")
  expect_error(
    topic_table(data.frame(Subject = c("S1", "S2", "S1"), Value = 1:3), topic_cols = "Subject"),
    class = "topictable_error_topic_cols_split"
  )
  expect_error(topic_table(d, caption = c("a", "b")), class = "topictable_error_caption")
  expect_error(topic_table(d, topic_labels = "yes"), class = "topictable_error_topic_labels")
  expect_error(topic_table(d, topic_cols = "Subject", topic_layout = "bad"), class = "topictable_error_topic_layout")
  expect_error(topic_table(d, topic_cols = "Subject", topic_continued = ""), class = "topictable_error_topic_continued")
  expect_error(topic_table(d, topic_rules = "yes"), class = "topictable_error_topic_rules")
  expect_error(topic_table(d, align = "middle"), class = "topictable_error_align")
  expect_error(topic_table(d, widths = c("wide", "auto")), class = "topictable_error_widths")
  expect_error(topic_table(d, header_cols = 5), class = "topictable_error_header_cols")
  expect_error(topic_table(d, topic_cols = "Subject", raw_cols = "Subject"), class = "topictable_error_raw_cols")
  expect_error(topic_table(d, raw_cols = NA_character_), class = "topictable_error_raw_cols")
  # Every error also inherits from the base topictable_error class.
  expect_error(topic_table(list(a = 1)), class = "topictable_error")
  expect_error(topic_table(d, widths = "bad"), class = "topictable_error")
})

test_that("typst_figure_rules returns the named breakable and caption_sticky rules", {
  expect_identical(typst_figure_rules(), .typst_figure_rules())
  expect_identical(names(typst_figure_rules()), c("breakable", "caption_sticky"))
})

test_that("topic_table refuses duplicate column names, zero-column frames, and widths on all-topic tables", {
  dup <- data.frame(a = c("*1*", "*2*"), a = c("*3*", "*4*"), check.names = FALSE)
  expect_error(
    topic_table(dup),
    regexp = "`x` has duplicate column name\\(s\\): 'a'",
    class = "topictable_error_data_frame"
  )
  expect_error(
    topic_table(data.frame()),
    regexp = "`x` must have at least one column",
    class = "topictable_error_data_frame"
  )
  expect_error(
    topic_table(data.frame(g = c("A", "B")), topic_cols = "g", widths = character(0)),
    regexp = "`widths` cannot be set on a table whose every column is a topic column",
    class = "topictable_error_widths"
  )
})

test_that("topic_table treats NA and NULL captions as no caption and refuses empty or blank captions", {
  d <- data.frame(Subject = c("S1", "S1"), Value = 1:2)
  for (none in list(NULL, NA, NA_character_)) {
    tbl <- topic_table(d, topic_cols = "Subject", caption = none)
    expect_null(tbl$caption)
    expect_true(any(grepl("caption: none,", format(tbl), fixed = TRUE)))
  }
  for (blank in list("", " \u00a0", "\u200b")) {
    expect_error(
      topic_table(d, topic_cols = "Subject", caption = blank),
      "`caption` must have visible text; use NULL or NA for no caption.",
      fixed = TRUE,
      class = "topictable_error_caption"
    )
  }
})

test_that("topic_table treats NA as no mark and refuses empty or blank topic_continued", {
  d <- data.frame(g = c("A", "A"), v = 1:2)
  for (none in list(NA, NA_character_, NA_real_)) {
    tbl <- topic_table(d, "g", topic_continued = none)
    expect_identical(tbl$topic_continued, "")
  }
  expect_identical(topic_table(d, "g", topic_continued = NULL)$topic_continued, "(continued)")
  for (blank in list("", " ", "\u00a0", "\u200b")) {
    expect_error(
      topic_table(d, "g", topic_continued = blank),
      "`topic_continued` must have visible text; use NA for no mark or NULL for the default.",
      fixed = TRUE,
      class = "topictable_error_topic_continued"
    )
  }
})

test_that("topic_table accepts non-sorted contiguous groups and renders them in input order", {
  d <- data.frame(Group = c("B", "B", "A", "A"), Value = 1:4)
  extract_data <- function(lines) {
    heads <- which(startsWith(lines, "#let topictable-topic-heads = "))
    builder <- which(lines == "#let topictable-topic-table(form, first, more, head, line, starts: (), mark: topictable-topic-plain, plan: none) = {")
    lines[heads:(builder - 1L)]
  }
  tbl <- topic_table(d, topic_cols = "Group")
  expect_identical(
    extract_data(format(tbl)),
    c(
      "#let topictable-topic-heads = ([*Group*],)",
      "#let topictable-topic-values = (",
      "  ([B], [A],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  (),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0,), ([1],)),",
      "  (2, (0,), ([2],)),",
      "  (1, (1,), ([3],)),",
      "  (2, (1,), ([4],)),",
      ")"
    )
  )
  tbl_header <- topic_table(d, topic_cols = "Group", topic_layout = "header")
  expect_identical(
    extract_data(format(tbl_header)),
    c(
      "#let topictable-topic-heads = ([*Group*],)",
      "#let topictable-topic-values = (",
      "  (),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([B], [A],),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0,), ([1],)),",
      "  (2, (0,), ([2],)),",
      "  (1, (1,), ([3],)),",
      "  (2, (1,), ([4],)),",
      ")"
    )
  )
  d_locale <- data.frame(g = c("b", "B", "a"), Value = 1:3)
  tbl_locale <- topic_table(d_locale, topic_cols = "g")
  expect_identical(
    extract_data(format(tbl_locale))[2:4],
    c(
      "#let topictable-topic-values = (",
      "  ([b], [B], [a],),",
      ")"
    )
  )
  d_nested <- data.frame(
    Group = c("A", "A", "B", "B"),
    Subject = c("S01", "S01", "S01", "S01"),
    Value = 1:4
  )
  tbl_nested <- topic_table(d_nested, topic_cols = c("Group", "Subject"))
  expect_identical(tbl_nested$topic_cols, c("Group", "Subject"))
  expect_identical(
    extract_data(format(tbl_nested)),
    c(
      "#let topictable-topic-heads = ([*Group*], [*Subject*],)",
      "#let topictable-topic-values = (",
      "  ([A], [B],),",
      "  ([S01],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  (),",
      "  (),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0,), ([1],)),",
      "  (3, (0, 0,), ([2],)),",
      "  (1, (1, 0,), ([3],)),",
      "  (3, (1, 0,), ([4],)),",
      ")"
    )
  )
})
