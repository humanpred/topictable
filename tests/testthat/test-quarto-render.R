# These tests render a real Quarto document to a Typst PDF and check the
# rendered text; see helper-quarto.R for the shared fixtures and the skip
# condition.

quarto_table_div <- function(label, caption, tbl_var = "tbl") {
  c(
    "```{r echo=FALSE, results='asis'}",
    "cat(\"```{=typst}\\n\", paste(unname(typst_figure_rules()), collapse = \"\\n\"), \"\\n```\\n\\n\", sep = \"\")",
    "```",
    "",
    sprintf("::: {#tbl-%s}", label),
    "",
    "```{r echo=FALSE}",
    tbl_var,
    "```",
    "",
    caption,
    "",
    ":::"
  )
}

test_that("a topic listing spans multiple pages with the header and topic repeating on each", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(c(
    "```{=typst}",
    # Several rows on a page: at 6cm the page is lower than Quarto's margins
    # together, and a topic cell is refused as running past the bottom one.
    "#set page(height: 12cm)",
    "```",
    "",
    "```{r echo=FALSE}",
    "d <- data.frame(time = 0:19, value = round((0:19) * 1.1, 1))",
    "tbl <- topic_table(d, topic_cols = 'time', caption = 'A topic-grouped listing')",
    "```",
    "",
    quarto_table_div("topiclisting", "A topic-grouped listing")
  ))

  expect_gte(length(pages), 3)
  # the column header ("value") and *some* topic-row text repeat on every
  # page the table continues onto -- check the last three pages, which are
  # guaranteed to be pure table continuation (no title/List of Tables noise).
  n <- length(pages)
  for (p in pages[(n - 2):n]) {
    expect_match(p, "value", fixed = TRUE)
  }
})

test_that("a table with a single topic group repeats that group's value once on every continuation page", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(c(
    "```{=typst}",
    "#set page(height: 12cm)", # several rows on a page
    "```",
    "",
    "```{r echo=FALSE}",
    "d <- data.frame(",
    "  subject = rep('S001', 20),",
    "  time = 0:19,",
    "  value = round((0:19) * 1.1, 1)",
    ")",
    "tbl <- topic_table(d, topic_cols = 'subject', caption = 'A single-subject listing')",
    "```",
    "",
    quarto_table_div("onesubject", "A single-subject listing")
  ))

  expect_gte(length(pages), 3)
  n <- length(pages)
  for (p in pages[(n - 2):n]) {
    expect_identical(lengths(regmatches(p, gregexpr("S001", p, fixed = TRUE))), 1L)
    expect_match(p, "value", fixed = TRUE)
  }
})

test_that("a topic listing repeats each topic value in its own column at the top of every page", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(
    c(
      "```{=typst}",
      "#set page(height: 12cm)",
      "```",
      "",
      "```{r echo=FALSE}",
      "d <- data.frame(",
      "  Part = rep(c('P1', 'P2'), times = c(21, 9)),",
      "  Subject = rep(c('S001', 'S002', 'S003'), times = c(10, 11, 9)),",
      "  time = sprintf('t%d', c(1:10, 1:11, 1:9)),",
      "  value = sprintf('r%02d', 1:30)",
      ")",
      "tbl <- topic_table(",
      "  d, topic_cols = c('Part', 'Subject'),",
      "  caption = 'Topics in columns', topic_continued = '(continued)'",
      ")",
      "```",
      "",
      quarto_table_div("topiccolumns", "Topics in columns")
    ),
    reader = pdftools::pdf_data
  )

  d <- data.frame(
    Part = rep(c("P1", "P2"), times = c(21, 9)),
    Subject = rep(c("S001", "S002", "S003"), times = c(10, 11, 9)),
    time = sprintf("t%d", c(1:10, 1:11, 1:9)),
    value = sprintf("r%02d", 1:30)
  )
  table_pages <- Filter(function(page) any(page$text %in% d$value), pages)
  # The table runs over several pages of several rows each, so every
  # subject and both parts continue onto a page after the one they start
  # on, and most rows are not the first of their page.
  rows_per_page <- vapply(table_pages, function(page) sum(d$value %in% page$text), integer(1))
  expect_gt(length(table_pages), 3)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 2L)
  rows_seen <- character(0)
  for (page in table_pages) {
    rows <- which(d$value %in% page$text)
    # Whether each row on the page is the first of its part, and of its
    # subject, on the page or in the table.
    first_on_page_part <- !duplicated(d$Part[rows])
    first_on_page_subject <- !duplicated(d$Subject[rows])
    starts_part <- !duplicated(d$Part)[rows]
    starts_subject <- !duplicated(d$Subject)[rows]
    for (idx in seq_along(rows)) {
      row <- rows[[idx]]
      line <- page[page$y == page$y[page$text == d$value[row]], ]
      # Every word on the row's line, left to right: a topic value where
      # its group starts or reaches this page, marked when it is repeated,
      # then the row's own cells.
      expect_identical(
        line$text[order(line$x)],
        c(
          if (first_on_page_part[idx]) c(d$Part[row], if (!starts_part[idx]) "(continued)"),
          if (first_on_page_subject[idx]) c(d$Subject[row], if (!starts_subject[idx]) "(continued)"),
          d$time[row],
          d$value[row]
        )
      )
    }
    # Topic values are on rows' lines only, under the "Part" and "Subject"
    # of the column header.
    topic_words <- page[page$text %in% c(d$Part, d$Subject), ]
    expect_identical(
      sort(topic_words$text),
      sort(c(unique(d$Part[rows]), unique(d$Subject[rows])))
    )
    expect_identical(unique(topic_words$x[topic_words$text %in% d$Part]), page$x[page$text == "Part"])
    expect_identical(unique(topic_words$x[topic_words$text %in% d$Subject]), page$x[page$text == "Subject"])
    rows_seen <- c(rows_seen, d$value[rows])
  }
  expect_identical(rows_seen, d$value)
})

test_that("a topic listing repeats its topic values on one line, at the left, on every page", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(
    c(
      "```{=typst}",
      "#set page(height: 12cm)",
      "```",
      "",
      "```{r echo=FALSE}",
      "d <- data.frame(",
      "  Part = 'P1',",
      "  Subject = rep(c('S001', 'S002'), each = 12),",
      "  time = rep(0:11, times = 2),",
      "  value = sprintf('r%02d', 1:24),",
      "  note = 'a note that makes the table wider than its topic line'",
      ")",
      "tbl <- topic_table(",
      "  d, topic_cols = c('Part', 'Subject'),",
      "  caption = 'Two topics', topic_layout = 'header', topic_labels = TRUE",
      ")",
      "```",
      "",
      quarto_table_div("twotopics", "Two topics")
    ),
    reader = pdftools::pdf_data
  )

  subject_of_row <- stats::setNames(rep(c("S001", "S002"), each = 12), sprintf("r%02d", 1:24))
  table_pages <- Filter(function(page) any(page$text %in% names(subject_of_row)), pages)
  # The table runs over several pages of several rows each, so both
  # subjects continue onto a page after the one they start on.
  rows_per_page <- vapply(table_pages, function(page) sum(names(subject_of_row) %in% page$text), integer(1))
  expect_gt(length(table_pages), 3)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 2L)
  for (page in table_pages) {
    subjects <- unique(unname(subject_of_row[intersect(names(subject_of_row), page$text)]))
    part_words <- page[page$text == "Part:", ]
    part_words <- part_words[order(part_words$y), ]
    # One topic line for each subject with rows on the page.
    expect_identical(nrow(part_words), length(subjects))
    for (idx in seq_len(nrow(part_words))) {
      line <- page[page$y == part_words$y[idx], ]
      # A subject whose first row is on an earlier page is continued here.
      first_row <- names(subject_of_row)[match(subjects[[idx]], subject_of_row)]
      # The whole line: both topics, the mark where the line is a repeat,
      # and nothing else.
      expect_identical(
        line$text[order(line$x)],
        c("Part:", "P1,", "Subject:", subjects[[idx]], if (!(first_row %in% page$text)) "(continued)")
      )
    }
    # The line starts at the table's left edge: no later than the header of
    # the first column, which is numeric and so right-aligned.
    expect_true(all(part_words$x <= page$x[page$text == "time"]))
  }
})

test_that("a topic_table without topic_cols is an ordinary (non-grouped) repeating-header table", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "tbl <- topic_table(data.frame(x = 1:2, y = c('a', 'b')), caption = 'An ordinary typst-backend table')",
    "```",
    "",
    quarto_table_div("ordinarytypst", "An ordinary typst-backend table")
  ))

  expect_match(txt, "An ordinary typst-backend table", fixed = TRUE)
  expect_match(txt, "Table 1", fixed = TRUE)
})

test_that("a topic_table compiles with topic columns, a continuation mark, rules, widths, and raw cells", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "d <- data.frame(",
    "  Subject = c('S001', 'S001', 'S003'),",
    "  Parameter = c('r.squared', 'lambda.z', 'none'),",
    "  Name = c('$r^2$', '$lambda_z$', NA)",
    ")",
    "tbl <- topic_table(",
    "  d, topic_cols = 'Subject', caption = 'A table with topic columns',",
    "  header_cols = 1, widths = c(Parameter = 'auto', Name = '1fr'),",
    "  topic_continued = '(continued)', raw_cols = 'Name'",
    ")",
    "```",
    "",
    quarto_table_div("topicattributes", "A table with topic columns")
  ))

  expect_match(txt, "A table with topic columns", fixed = TRUE)
  # The topic column is a column, named in the column header.
  expect_match(txt, "Subject\\s+Parameter\\s+Name")
  # Each value is printed once for its group; on one page nothing is
  # repeated, so nothing is marked.
  expect_identical(lengths(regmatches(txt, gregexpr("S001", txt, fixed = TRUE))), 1L)
  expect_identical(lengths(regmatches(txt, gregexpr("S003", txt, fixed = TRUE))), 1L)
  expect_no_match(txt, "(continued)", fixed = TRUE)
  expect_no_match(txt, "$", fixed = TRUE)
  expect_match(txt, "\U0001D45F2", fixed = TRUE)
})

test_that("a topic_table compiles with its rules, widths, row-header rule, topic labels, and raw cells", {
  skip_quarto_tests()

  txt <- render_typst_pdf(c(
    "```{r echo=FALSE}",
    "d <- data.frame(",
    "  Subject = c('S001', 'S002', 'S003'),",
    "  Parameter = c('r.squared', 'lambda.z', 'none'),",
    "  Name = c('$r^2$', '$lambda_z$', NA)",
    ")",
    "tbl <- topic_table(",
    "  d, topic_cols = 'Subject', caption = 'A table with every attribute',",
    "  header_cols = 1, widths = c(Parameter = 'auto', Name = '1fr'),",
    "  topic_layout = 'header', topic_labels = TRUE, raw_cols = 'Name'",
    ")",
    "```",
    "",
    quarto_table_div("attributes", "A table with every attribute")
  ))

  expect_match(txt, "A table with every attribute", fixed = TRUE)
  expect_match(txt, "Subject: S001", fixed = TRUE)
  expect_match(txt, "Subject: S003", fixed = TRUE)
  # The math is typeset: its markup is not printed, and the symbols are.
  expect_no_match(txt, "$", fixed = TRUE)
  expect_no_match(txt, "lambda_z", fixed = TRUE)
  # Typst sets math variables in mathematical italic (U+1D45F is r, U+1D706
  # is lambda, U+1D467 is z).
  expect_match(txt, "\U0001D45F2", fixed = TRUE)
  expect_match(txt, "\U0001D706\U0001D467", fixed = TRUE)
})

test_that("a topic_table with rules and a row-header column repeats its header on every page", {
  skip_quarto_tests()

  pages <- render_typst_pdf_pages(c(
    "```{r echo=FALSE}",
    "d <- data.frame(Row = sprintf('R%03d', 1:150), Value = 1:150)",
    "tbl <- topic_table(d, caption = 'A long table with rules', header_cols = 1)",
    "```",
    "",
    quarto_table_div("longrules", "A long table with rules")
  ))

  table_pages <- pages[grepl("R[0-9]{3}", pages)]
  expect_gt(length(table_pages), 1)
  for (page in table_pages) {
    expect_match(page, "Row\\s+Value")
  }
  expect_match(paste(table_pages, collapse = "\n"), "R150", fixed = TRUE)
})

test_that("a topic listing with the \"auto\" topic layout takes, in a rendered report, the form it can be laid out in", {
  skip_quarto_tests()

  # A subject of one long word beside a parameter and eight columns, on a
  # page 15cm wide with Quarto's margins: as a column the subject would be
  # narrower than its word, and the report would not compile.
  pages <- render_typst_pdf_pages(
    c(
      "```{=typst}",
      "#set page(width: 15cm)",
      "```",
      "",
      "```{r echo=FALSE}",
      "d <- data.frame(",
      "  Subject = rep(c('AAAAAAAAAAAAAAz0', 'AAAAAAAAAAAAAAz1'), each = 3),",
      "  Parameter = rep(c('AUCinf', 'Cmax', 'Tmax'), 2)",
      ")",
      "for (name in LETTERS[1:8]) d[[name]] <- 'W'",
      "d$id <- sprintf('r%02d', 1:6)",
      "tbl <- topic_table(d, topic_cols = 'Subject', caption = 'A listing that finds its form', topic_layout = 'auto')",
      "```",
      "",
      quarto_table_div("autolisting", "A listing that finds its form"),
      "",
      "```{=typst}",
      typst_forms_page,
      "#context [CAPTION=#query(<topictable-topic-form>).first().value.caption.replace(\" \", \"_\")]",
      "```"
    ),
    reader = pdftools::pdf_data
  )

  # What the table says of itself, on the last page: the layout asked for,
  # the form it took, and its caption.
  said <- grep("=", pages[[length(pages)]]$text, fixed = TRUE, value = TRUE)
  expect_identical(
    sort(said),
    c("CAPTION=A_listing_that_finds_its_form", "F1-asked=auto", "F1-columns=", "F1-heading=Subject")
  )
  # The rendered table: each subject once, alone on its line above its
  # rows, and each row with its parameter and its eight cells.
  places <- word_places(pages[-length(pages)])
  for (subject in c("AAAAAAAAAAAAAAz0", "AAAAAAAAAAAAAAz1")) {
    line <- places[places$text == subject, ]
    expect_identical(nrow(line), 1L)
    expect_identical(places$text[places$page == line$page & places$y == line$y], subject)
  }
  parameters <- rep(c("AUCinf", "Cmax", "Tmax"), 2)
  for (row in 1:6) {
    id <- places[places$text == sprintf("r%02d", row), ]
    expect_identical(nrow(id), 1L)
    expect_identical(
      places$text[places$page == id$page & places$y == id$y],
      c(parameters[[row]], rep("W", 8), sprintf("r%02d", row))
    )
  }
  # Each subject's line is above its first row, and the second subject's
  # below the first subject's last row.
  first <- places[places$text == "AAAAAAAAAAAAAAz0", ]
  second <- places[places$text == "AAAAAAAAAAAAAAz1", ]
  expect_identical(c(first$page, second$page), places$page[match(c("r01", "r04"), places$text)])
  expect_lt(first$y, places$y[places$text == "r01"])
  expect_gt(second$y, places$y[places$text == "r03"])
  expect_lt(second$y, places$y[places$text == "r04"])
})

test_that("topic tables in a page wrapper are each on the page decided, with their footnotes, references and list of tables", {
  skip_quarto_tests()

  # Two wrappers: two tables of eleven numbers, which go on landscape pages
  # together, each with a footnote, and a narrow one, which stays portrait.
  rendered <- render_typst_pdf_pages(
    c(
      "```{r echo=FALSE}",
      "wide <- function(k) {",
      "  d <- data.frame(id = sprintf('w%d%02d', k, 1:12))",
      "  for (j in 1:11) d[[sprintf('value%02d', j)]] <- round(1e4 * cos((1:12) * j + k), 1)",
      "  d",
      "}",
      "first <- list(",
      "  topic_table(wide(1), caption = 'First wide table'),",
      "  topic_table(wide(2), caption = 'Second wide table')",
      ")",
      "narrow <- list(",
      "  topic_table(data.frame(Arm = rep(c('A', 'B'), each = 3), id = sprintf('n%02d', 1:6)), topic_cols = 'Arm', caption = 'A narrow table')",
      ")",
      "emit_wrapped <- function(tables, labels, captions, suffixes) {",
      "  cat('```{=typst}\\n', paste(topic_table_page_open(tables, labels = paste0('tbl-', labels), page_orientation = 'auto'), collapse = '\\n'), '\\n```\\n\\n', sep = '')",
      "  for (i in seq_along(tables)) {",
      "    cat('```{=typst}\\n', paste(unname(typst_figure_rules()), collapse = '\\n'), '\\n```\\n\\n', sep = '')",
      "    cat('::: {#tbl-', labels[[i]], '}\\n\\n```{=typst}\\n', topic_table_page_slot(i), '\\n```\\n\\n', captions[[i]], '\\n\\n:::\\n', suffixes[[i]], sep = '')",
      "  }",
      "  cat('\\n\\n```{=typst}\\n', topic_table_page_close(), '\\n```\\n\\n', sep = '')",
      "}",
      "```",
      "",
      "See @tbl-widea, @tbl-wideb and @tbl-narrow.",
      "",
      "```{r echo=FALSE, results='asis'}",
      "emit_wrapped(first, c('widea', 'wideb'), c('First wide table', 'Second wide table'), c('\\n\\nFootnoteone of the first.\\n\\n', '\\n\\nFootnotetwo of the second.\\n\\n'))",
      "```",
      "",
      "Text between the printed tables.",
      "",
      "```{r echo=FALSE, results='asis'}",
      "emit_wrapped(narrow, 'narrow', 'A narrow table', '\\n\\n')",
      "```",
      "",
      "```{=typst}",
      typst_pages_page,
      "```"
    ),
    reader = function(pdf) {
      sizes <- pdftools::pdf_pagesize(pdf)
      list(pages = pdftools::pdf_data(pdf), landscape = sizes$width > sizes$height)
    }
  )
  pages <- rendered$pages
  n <- length(pages)
  # What each wrapper decided, as it says it (the last page also has its
  # page number).
  said <- grep("^W", pages[[n]]$text, value = TRUE)
  expect_identical(said, c("W1-1=auto/2/landscape/0/false/false", "W1-2=auto/2/landscape/0/false/false", "W2-1=auto/1/portrait/0/false/false"))
  rendered$pages <- pages[-n]
  rendered$landscape <- rendered$landscape[-n]
  expect_true(all(table_landscape(rendered, c(sprintf("w1%02d", 1:12), sprintf("w2%02d", 1:12), "Footnoteone", "Footnotetwo"))))
  expect_false(any(table_landscape(rendered, c(sprintf("n%02d", 1:6), "between"))))
  # The references and the list of tables number the tables as before.
  words <- unlist(lapply(rendered$pages, function(p) p$text))
  text <- paste(words, collapse = " ")
  expect_match(text, "See Table 1, Table 2 and Table 3.", fixed = TRUE)
  expect_match(text, "Table 1: First wide table", fixed = TRUE)
  expect_match(text, "Table 3: A narrow table", fixed = TRUE)
  expect_match(text, "List of Tables", fixed = TRUE)
  expect_match(text, "Table 2 Second wide table", fixed = TRUE)
})

# The body of a report of tables, each after a block that leaves room at the
# foot of its page for the caption and none for the first rows; `sticky`
# says whether the caption rule is kept or removed from the figure rules.
# The heights of the blocks rest on the metrics of Typst's default font and
# on Quarto's page.
caption_report <- function(spaces, sticky) {
  c(
    "```{r echo=FALSE}",
    "printed <- function(i, sticky) {",
    "  rules <- if (sticky) typst_figure_rules() else typst_figure_rules()[['breakable']]",
    "  cat('```{=typst}\\n', paste(unname(rules), collapse = '\\n'), '\\n```\\n\\n', sep = '')",
    "  d <- data.frame(Parameter = sprintf('r%d%03d', i, 1:3), Value = 1:3)",
    "  cat('::: {#tbl-cap', i, '}\\n\\n', as.character(knitr::knit_print(topic_table(d, caption = sprintf('Capword%d', i)))), '\\n\\nCapword', i, '\\n\\n:::\\n\\n', sep = '')",
    "}",
    "```",
    unlist(lapply(seq_along(spaces), caption_report_table, spaces = spaces, sticky = sticky))
  )
}

# The `i`-th table of `caption_report()`, on a page of its own.
caption_report_table <- function(i, spaces, sticky) {
  c(
    "```{=typst}", "#pagebreak()", sprintf("#block(height: %dpt)[Spacer%d]", spaces[[i]], i), "```", "",
    "```{r results='asis', echo=FALSE}", sprintf("printed(%d, %s)", i, sticky), "```", ""
  )
}

test_that("a topic_table's caption is not left alone at the foot of a page in a rendered report", {
  skip_quarto_tests()
  spaces <- c(565L, 575L, 585L)
  for (sticky in c(FALSE, TRUE)) {
    pages <- render_typst_pdf_pages(caption_report(spaces, sticky), reader = pdftools::pdf_data)
    for (i in seq_along(spaces)) {
      spacer <- word_pages(pages, sprintf("Spacer%d", i))
      # The first page lists the tables. Without the rule, the caption is
      # left on the page of the block.
      info <- sprintf("table %d, caption rule %s", i, if (sticky) "kept" else "removed")
      expect_identical(word_pages(pages, sprintf("Capword%d", i)), c(1L, if (sticky) spacer + 1L else spacer), info = info)
      expect_identical(word_pages(pages, sprintf("r%d001", i)), spacer + 1L, info = info)
    }
  }
})
