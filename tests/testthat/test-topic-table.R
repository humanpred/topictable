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
    align = c(Parameter = "left", Value = "right"),
    widths = c(Parameter = "3cm", Value = "auto"),
    header_cols = 1,
    raw_cols = "Parameter",
    topic_labels = TRUE,
    topic_layout = c(Part = "header", Subject = "column"),
    topic_continued = "(cont.)",
    topic_rule = TRUE
  )
  expect_s3_class(tbl, "topic_table")
  expect_s3_class(tbl$options, "topictable_options")
  expect_identical(tbl$x, d)
  expect_identical(tbl$topic_cols, c("Part", "Subject"))
  expect_identical(tbl$caption, "PK parameters")
  expect_identical(tbl$options$topic$labels, TRUE)
  expect_identical(tbl$options$topic$layout, c(Part = "header", Subject = "column"))
  expect_identical(tbl$options$topic$continued, "(cont.)")
  expect_identical(tbl$options$topic$rule$show, TRUE)
  expect_identical(tbl$options$topic$keep_groups, TRUE)
  expect_identical(tbl$align, c("left", "right"))
  expect_identical(tbl$widths, c("3cm", "auto"))
  expect_identical(tbl$header_cols, 1L)
  expect_identical(tbl$raw_cols, "Parameter")
  expect_identical(topic_table(d)$options$topic$rule$show, FALSE)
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
  expect_error(topic_table(d, topic_rule = "yes"), class = "topictable_error_topic_rule")
  expect_error(topic_table(d, topic_rule_show = "yes"), class = "topictable_error_topic_rule_show")
  expect_error(topic_table(d, topic_rules = TRUE), class = "topictable_error_options")
  expect_error(topic_table(d, bogus = 1), class = "topictable_error_options")
  expect_error(topic_table(d, options = "bad"), class = "topictable_error_options")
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

test_that("topic_table treats NA as no mark, NULL as the default, and refuses empty or blank topic_continued", {
  d <- data.frame(g = c("A", "A"), v = 1:2)
  expect_identical(topic_table(d, "g")$options$topic$continued, "(continued)")
  expect_identical(topic_table(d, "g", topic_continued = NULL)$options$topic$continued, "(continued)")
  for (none in list(NA, NA_character_, NA_real_)) {
    tbl <- topic_table(d, "g", topic_continued = none)
    expect_null(tbl$options$topic$continued)
    expect_identical(format(tbl)[[1L]], "#let topictable-topic-continued = []")
  }
  for (blank in list("", " ", "\u00a0", "\u200b")) {
    expect_error(
      topic_table(d, "g", topic_continued = blank),
      "`topic_continued` must be NA or a single non-blank string.",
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

test_that("topic_table S3 generic handles data.frame and tibble via topic_table.data.frame", {
  d <- data.frame(
    Subject = c("S1", "S1", "S2"),
    Time = c(0, 1, 0),
    Value = c(1.5, 2.5, 3.5)
  )
  tbl_df <- topic_table(d, topic_cols = "Subject", caption = "Listing", topic_rule = TRUE)
  expect_s3_class(tbl_df, "topic_table")
  expect_identical(tbl_df$topic_cols, "Subject")

  skip_if_not_installed("tibble")
  tib <- tibble::as_tibble(d)
  tbl_tib <- topic_table(tib, topic_cols = "Subject", caption = "Listing", topic_rule = TRUE)
  expect_s3_class(tbl_tib, "topic_table")
  expect_identical(tbl_tib$topic_cols, "Subject")
  expect_identical(format(tbl_tib), format(tbl_df))
  expect_identical(format(topic_table(tib)), format(topic_table(d)))
})

test_that("topic_table.grouped_df uses grouping variables as default topic_cols and drops grouping", {
  d <- data.frame(
    Part = c("A", "A", "B"),
    Subject = c("S1", "S1", "S2"),
    Value = c(1.5, 2.5, 3.5)
  )
  gd <- structure(
    d,
    groups = data.frame(
      Part = c("A", "B"),
      Subject = c("S1", "S2"),
      .rows = I(list(1:2, 3L))
    ),
    class = c("grouped_df", "tbl_df", "tbl", "data.frame")
  )

  tbl_gd <- topic_table(gd)
  tbl_ref <- topic_table(d, topic_cols = c("Part", "Subject"))
  expect_s3_class(tbl_gd, "topic_table")
  expect_identical(tbl_gd$topic_cols, c("Part", "Subject"))
  expect_identical(class(tbl_gd$x), c("tbl_df", "tbl", "data.frame"))
  expect_null(attr(tbl_gd$x, "groups"))
  expect_identical(format(tbl_gd), format(tbl_ref))

  # Additional arguments and options forward to topic_table.data.frame().
  tbl_gd_opts <- topic_table(
    gd,
    caption = "Grouped",
    options = list(topic_labels = TRUE),
    topic_layout = "header",
    topic_rule = TRUE
  )
  tbl_ref_opts <- topic_table(
    d,
    topic_cols = c("Part", "Subject"),
    caption = "Grouped",
    options = list(topic_labels = TRUE),
    topic_layout = "header",
    topic_rule = TRUE
  )
  expect_identical(format(tbl_gd_opts), format(tbl_ref_opts))

  # Explicit topic_cols overrides the grouping variables.
  tbl_override <- topic_table(gd, topic_cols = "Part")
  expect_identical(tbl_override$topic_cols, "Part")
  expect_identical(class(tbl_override$x), c("tbl_df", "tbl", "data.frame"))
  expect_null(attr(tbl_override$x, "groups"))
  expect_identical(format(tbl_override), format(topic_table(d, topic_cols = "Part")))

  tbl_plain <- topic_table(gd, topic_cols = character(0))
  expect_identical(tbl_plain$topic_cols, character(0))
  expect_identical(format(tbl_plain), format(topic_table(d)))

  # Empty grouping (only `.rows`) yields no topic_cols.
  gd_empty <- structure(
    d,
    groups = data.frame(.rows = I(list(1:3))),
    class = c("grouped_df", "tbl_df", "tbl", "data.frame")
  )
  expect_identical(topic_table(gd_empty)$topic_cols, character(0))

  # Non-contiguous grouped_df still triggers split-group validation.
  d_split <- data.frame(Part = c("A", "B", "A"), Value = 1:3)
  gd_split <- structure(
    d_split,
    groups = data.frame(Part = c("A", "B"), .rows = I(list(c(1L, 3L), 2L))),
    class = c("grouped_df", "tbl_df", "tbl", "data.frame")
  )
  expect_error(topic_table(gd_split), class = "topictable_error_topic_cols_split")
})

test_that("topic_table.grouped_df works with dplyr::group_by()", {
  skip_if_not_installed("dplyr")
  d <- data.frame(
    Part = c("A", "A", "B"),
    Subject = c("S1", "S1", "S2"),
    Value = c(1.5, 2.5, 3.5)
  )
  gd <- dplyr::group_by(d, Part, Subject)
  tbl_gd <- topic_table(gd, topic_rule = TRUE)
  expect_identical(tbl_gd$topic_cols, c("Part", "Subject"))
  expect_false(inherits(tbl_gd$x, "grouped_df"))
  expect_null(attr(tbl_gd$x, "groups"))
  expect_identical(
    format(tbl_gd),
    format(topic_table(d, topic_cols = c("Part", "Subject"), topic_rule = TRUE))
  )

  # Explicit topic_cols overrides dplyr grouping.
  tbl_override <- topic_table(gd, topic_cols = "Part")
  expect_identical(tbl_override$topic_cols, "Part")
  expect_identical(format(tbl_override), format(topic_table(d, topic_cols = "Part")))
})

test_that("topic_table.topic_table overrides arguments and merges options onto stored options", {
  old <- options(topictable.options = NULL)
  on.exit(options(old), add = TRUE)

  d <- data.frame(
    Part = c("A", "A", "B"),
    Subject = c("S1", "S1", "S2"),
    Parameter = c("Cmax", "Tmax", "Cmax"),
    Value = c(1.5, 2.5, 3.5)
  )
  base_tbl <- topic_table(
    d,
    topic_cols = "Part",
    caption = "Original",
    align = c(Parameter = "center"),
    widths = c(Subject = "2cm", Parameter = "3cm", Value = "auto"),
    header_cols = 1,
    raw_cols = "Parameter",
    topic_labels = TRUE,
    topic_rule = TRUE,
    topic_continued = "(cont.)"
  )

  # Calling with no overrides preserves everything identically.
  expect_identical(topic_table(base_tbl), base_tbl)

  # Overriding individual arguments replaces only those arguments.
  re_cap <- topic_table(base_tbl, caption = "Updated")
  expect_identical(re_cap$caption, "Updated")
  expect_identical(re_cap$topic_cols, "Part")
  expect_identical(re_cap$align, c("left", "center", "right"))
  expect_identical(re_cap$widths, c("2cm", "3cm", "auto"))
  expect_identical(re_cap$header_cols, 1L)
  expect_identical(re_cap$raw_cols, "Parameter")
  expect_identical(re_cap$options, base_tbl$options)

  # Explicit NULL clears optional data arguments.
  cleared <- topic_table(
    base_tbl,
    caption = NULL,
    align = NULL,
    widths = NULL,
    header_cols = NULL,
    raw_cols = character(0)
  )
  expect_null(cleared$caption)
  expect_identical(cleared$align, c("left", "left", "right"))
  expect_null(cleared$widths)
  expect_identical(cleared$header_cols, 0L)
  expect_identical(cleared$raw_cols, character(0))

  # Changing topic_cols re-resolves stored input align/widths/header_cols cleanly.
  simple <- topic_table(d, topic_cols = "Part", align = c(Parameter = "center"))
  two_topics <- topic_table(simple, topic_cols = c("Part", "Subject"))
  expect_identical(two_topics$topic_cols, c("Part", "Subject"))
  expect_identical(two_topics$align, c("center", "right"))

  # Default header_cols (NULL) does not block overriding to an all-topic table.
  two_col <- topic_table(d[c("Part", "Subject")])
  all_topic <- topic_table(two_col, topic_cols = c("Part", "Subject"))
  expect_identical(all_topic$topic_cols, c("Part", "Subject"))
  expect_identical(all_topic$header_cols, 0L)

  # `...` options apply on top of stored options.
  via_dots <- topic_table(base_tbl, topic_layout = "header", topic_continued = NA)
  expect_identical(via_dots$options$topic$layout, "header")
  expect_null(via_dots$options$topic$continued)
  expect_identical(via_dots$options$topic$labels, TRUE)
  expect_identical(via_dots$options$topic$rule$show, TRUE)

  # Plain-list `options` deep-merges onto stored options, and `...` beats `options`.
  via_list <- topic_table(
    base_tbl,
    options = list(topic_layout = "header", topic_rule = FALSE),
    topic_layout = "auto"
  )
  expect_identical(via_list$options$topic$layout, "auto")
  expect_identical(via_list$options$topic$rule$show, FALSE)
  expect_identical(via_list$options$topic$labels, TRUE)
  expect_identical(via_list$options$topic$continued, "(cont.)")

  # Full `topictable_options` object replaces stored options verbatim, and `...` beats it.
  via_obj <- topic_table(
    base_tbl,
    options = topictable_options(topic_layout = "header"),
    topic_rule = TRUE
  )
  expect_identical(via_obj$options$topic$layout, "header")
  expect_identical(via_obj$options$topic$rule$show, TRUE)
  expect_identical(via_obj$options$topic$labels, FALSE)
  expect_identical(via_obj$options$topic$continued, "(continued)")

  # Ambient session defaults do not alter topic_table(existing).
  options(topictable.options = list(topic_layout = "header", topic_rule = FALSE))
  expect_identical(topic_table(base_tbl)$options, base_tbl$options)
  expect_identical(topic_table(base_tbl, caption = "Still frozen")$options, base_tbl$options)

  # Invalid options or unknown `...` names abort with topictable_error_options.
  expect_error(topic_table(base_tbl, bogus = 1), class = "topictable_error_options")
  expect_error(topic_table(base_tbl, options = "bad"), class = "topictable_error_options")
})

test_that("topic_table.default refuses non-data.frame inputs with topictable_error_data_frame", {
  for (bad in list(list(a = 1), 1:3, "text", matrix(1:4, nrow = 2), NULL)) {
    err <- expect_error(topic_table(bad), class = "topictable_error_data_frame")
    expect_s3_class(err, "topictable_error")
  }
})

test_that("topic_table resolves session defaults, options, and ... with outermost winning and freezes at construction", {
  old <- options(topictable.options = NULL)
  on.exit(options(old), add = TRUE)

  d <- data.frame(Subject = c("S1", "S1", "S2"), Value = 1:3)

  # `...` beats `options =` (both object and list forms).
  from_obj <- topic_table(
    d,
    "Subject",
    options = topictable_options(topic_layout = "header", topic_labels = TRUE, topic_rule = TRUE),
    topic_layout = "column",
    topic_rule = FALSE
  )
  expect_identical(from_obj$options$topic$layout, "column")
  expect_identical(from_obj$options$topic$labels, TRUE)
  expect_identical(from_obj$options$topic$rule$show, FALSE)

  from_list <- topic_table(
    d,
    "Subject",
    options = list(topic_layout = "header", topic_labels = TRUE),
    topic_layout = "column"
  )
  expect_identical(from_list$options$topic$layout, "column")
  expect_identical(from_list$options$topic$labels, TRUE)

  # Session default reaches a new table and affects its Typst output.
  options(topictable.options = topictable_options(
    topic_layout = "header",
    topic_labels = TRUE,
    topic_rule = TRUE,
    topic_continued = "(more)"
  ))
  tbl_session <- topic_table(d, "Subject")
  expect_identical(tbl_session$options$topic$layout, "header")
  expect_identical(tbl_session$options$topic$labels, TRUE)
  expect_identical(tbl_session$options$topic$rule$show, TRUE)
  expect_identical(tbl_session$options$topic$continued, "(more)")
  expect_identical(
    format(tbl_session),
    format(topic_table(
      d, "Subject",
      options = topictable_options(
        topic_layout = "header", topic_labels = TRUE,
        topic_rule = TRUE, topic_continued = "(more)"
      )
    ))
  )
  frozen_lines <- format(tbl_session)

  # Plain list in `options =` merges onto the session default; `...` overrides both.
  tbl_merged <- topic_table(d, "Subject", options = list(topic_labels = FALSE), topic_continued = NA)
  expect_identical(tbl_merged$options$topic$layout, "header")
  expect_identical(tbl_merged$options$topic$labels, FALSE)
  expect_identical(tbl_merged$options$topic$rule$show, TRUE)
  expect_null(tbl_merged$options$topic$continued)

  # Full `topictable_options` object in `options =` replaces the session default verbatim.
  tbl_replaced <- topic_table(d, "Subject", options = topictable_options(topic_rule = FALSE))
  expect_identical(tbl_replaced$options$topic$layout, "column")
  expect_identical(tbl_replaced$options$topic$labels, FALSE)
  expect_identical(tbl_replaced$options$topic$rule$show, FALSE)
  expect_identical(tbl_replaced$options$topic$continued, "(continued)")

  # Changing the session default later does not affect a table already made.
  options(topictable.options = list(topic_layout = "column", topic_rule = FALSE, topic_continued = NA))
  expect_identical(tbl_session$options$topic$layout, "header")
  expect_identical(tbl_session$options$topic$rule$show, TRUE)
  expect_identical(tbl_session$options$topic$continued, "(more)")
  expect_identical(format(tbl_session), frozen_lines)
})

test_that("topic_table_page_open reads page options from session defaults, options, and ...", {
  old <- options(topictable.options = NULL)
  on.exit(options(old), add = TRUE)

  t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")))

  # Default reproduces today's default (`asked: "auto", limit: auto`).
  out_def <- topic_table_page_open(list(t1))
  expect_identical(
    out_def[startsWith(out_def, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)["
  )

  # Options object and `...` override (outermost wins).
  out_obj <- topic_table_page_open(
    list(t1),
    options = topictable_options(page_orientation = "landscape", page_limit = 1.5)
  )
  expect_identical(
    out_obj[startsWith(out_obj, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"landscape\", limit: 1.5)["
  )
  out_dots <- topic_table_page_open(
    list(t1),
    options = topictable_options(page_orientation = "landscape", page_limit = 1.5),
    page_orientation = "portrait"
  )
  expect_identical(
    out_dots[startsWith(out_dots, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"portrait\", limit: 1.5)["
  )

  # Session default reaches topic_table_page_open(), plain list merges, NA clears limit.
  options(topictable.options = list(page_orientation = "landscape", page_limit = 2))
  out_sess <- topic_table_page_open(list(t1))
  expect_identical(
    out_sess[startsWith(out_sess, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"landscape\", limit: 2)["
  )
  out_list <- topic_table_page_open(list(t1), options = list(page_orientation = "portrait"))
  expect_identical(
    out_list[startsWith(out_list, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"portrait\", limit: 2)["
  )
  out_clear <- topic_table_page_open(list(t1), page_limit = NA)
  expect_identical(
    out_clear[startsWith(out_clear, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"landscape\", limit: auto)["
  )
})

test_that("typst_figure_rules and .typst_figure_rules read figure options from session defaults, options, and ...", {
  old <- options(topictable.options = NULL)
  on.exit(options(old), add = TRUE)

  # Defaults are byte-for-byte identical to today's rules.
  default_rules <- c(
    breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
    caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)"
  )
  expect_identical(typst_figure_rules(), default_rules)
  expect_identical(.typst_figure_rules(), default_rules)

  # Flattened `...` overrides.
  expect_identical(
    typst_figure_rules(figure_breakable = FALSE, figure_caption_sticky = FALSE, figure_caption_position = "bottom"),
    c(
      breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: false)",
      caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: false)"
    )
  )

  # Options object and `...` beating `options =`.
  expect_identical(
    typst_figure_rules(
      options = topictable_options(figure_breakable = FALSE, figure_caption_position = "bottom"),
      figure_breakable = TRUE
    ),
    c(
      breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
      caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: true)"
    )
  )

  # Session default reaches both typst_figure_rules() and .typst_figure_rules().
  options(topictable.options = list(figure_breakable = FALSE, figure_caption_position = "bottom"))
  expected_session <- c(
    breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: false)",
    caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: true)"
  )
  expect_identical(typst_figure_rules(), expected_session)
  expect_identical(.typst_figure_rules(), expected_session)
  expect_identical(
    typst_figure_rules(options = list(figure_caption_sticky = FALSE)),
    c(
      breakable = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: false)",
      caption_sticky = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: false)"
    )
  )

  # Invalid options error with their classed errors.
  expect_error(typst_figure_rules(figure_breakable = "no"), class = "topictable_error_figure_breakable")
  expect_error(typst_figure_rules(figure_caption_sticky = NA), class = "topictable_error_figure_caption_sticky")
  expect_error(typst_figure_rules(figure_caption_position = "left"), class = "topictable_error_figure_caption_position")
  expect_error(typst_figure_rules(bogus = 1), class = "topictable_error_options")
})

test_that("a table refuses page and figure options, which the page wrapper and figure rules take", {
  d <- data.frame(A = c("a", "a", "b"), x = 1:3)
  expect_error(topic_table(d, "A", page_orientation = "landscape"), class = "topictable_error_disallowed")
  expect_error(topic_table(d, "A", figure_breakable = FALSE), class = "topictable_error_disallowed")
  # From an options object they are dropped, not refused.
  tt <- topic_table(d, "A", options = topictable_options(page_orientation = "landscape"))
  expect_null(tt$options$page)
  expect_null(tt$options$figure)
})

test_that("a table made again with other topic columns needs a layout that matches them", {
  d <- data.frame(A = c("a", "a", "b"), B = c("p", "q", "r"), x = 1:3)
  t1 <- topic_table(d, c("A", "B"), topic_layout = c("header", "column"))
  expect_error(topic_table(t1, topic_cols = "A"), class = "topictable_error_topic_layout")
  expect_identical(topic_table(t1, topic_cols = "A", topic_layout = "header")$options$topic$layout, "header")
})

test_that("restyling a table with NULL options keeps them, and NA clears them", {
  d <- data.frame(g = c("A", "A"), v = 1:2)
  tt <- topic_table(d, "g", font_size = 9, topic_continued = "(cont.)", header_fill = "grey90")
  same <- topic_table(tt, font_size = NULL, topic_continued = NULL, header_fill = NULL)
  expect_identical(same$options, tt$options)
  cleared <- topic_table(tt, font_size = NA, topic_continued = NA, header_fill = NA)
  expect_null(cleared$options$font$size)
  expect_null(cleared$options$topic$continued)
  expect_null(cleared$options$header$fill$color)
})

test_that("topic_table refuses columns that hold several columns", {
  d <- data.frame(g = c("a", "b"))
  d$m <- matrix(1:4, nrow = 2)
  expect_error(topic_table(d), regexp = "column(s) that hold several columns", fixed = TRUE, class = "topictable_error_data_frame")
  d$m <- data.frame(p = 1:2)
  expect_error(topic_table(d), regexp = "column(s) that hold several columns", fixed = TRUE, class = "topictable_error_data_frame")
  d$m <- matrix(1:2, nrow = 2)
  e <- data.frame(g = c("a", "b"), m = 1:2)
  expect_identical(format(topic_table(d)), format(topic_table(e)))
})

test_that("topic_table refuses missing and empty column names", {
  for (bad in c(NA, "")) {
    d <- stats::setNames(data.frame(1:2, 3:4), c("a", bad))
    expect_error(topic_table(d), regexp = "must have a name for every column", class = "topictable_error_data_frame")
  }
})

test_that("arguments after `...` are not matched by a part of their name", {
  d <- data.frame(g = c("a", "b"), n = 1:2)
  expect_identical(topic_table(d, "g", header = NA)$header_cols, 0L)
  expect_identical(
    topic_table(d, "g", header = list(fill = "red"))$options,
    topic_table(d, "g", header_fill = "red")$options
  )
  expect_error(topic_table(d, "g", cap = "x"), class = "topictable_error_options")
  expect_error(topic_table(topic_table(d, "g"), raw = "n"), class = "topictable_error_options")
  for (topic in list(list(layout = "header"), NA, TRUE)) {
    expect_error(
      topic_table(d, topic = topic),
      regexp = "give topic options as `topic_layout = `",
      fixed = TRUE,
      class = "topictable_error_topic_cols"
    )
  }
})

test_that("caption is given by name to every method", {
  d <- data.frame(g = c("a", "b"), n = 1:2)
  grouped <- structure(
    d,
    class = c("grouped_df", "tbl_df", "tbl", "data.frame"),
    groups = data.frame(g = c("a", "b"), .rows = I(list(1L, 2L)))
  )
  for (x in list(d, grouped, topic_table(d, "g"))) {
    expect_identical(topic_table(x, "g", caption = "Cap")$caption, "Cap")
    expect_error(topic_table(x, "g", "Cap"), class = "topictable_error_options")
  }
})

test_that("a date-time column can be a topic column or a raw column", {
  d <- data.frame(n = 1:2)
  d$t <- as.POSIXct(c("2020-01-01 00:00:00", "2020-01-01 10:30:15"), tz = "UTC")
  topic <- format(topic_table(d, "t"))
  expect_identical(sum(grepl("[2020\\-01\\-01 00:00:00], [2020\\-01\\-01 10:30:15]", topic, fixed = TRUE)), 1L)
  raw <- format(topic_table(d, raw_cols = "t"))
  expect_identical(sum(grepl("[2020-01-01 00:00:00]", raw, fixed = TRUE)), 1L)
})
