# A document of tables in one page wrapper, as a Quarto document writes it,
# without Quarto: the wrapper's opening, a breakable figure for each table
# with the table's slot in it, and the wrapper's close.
#
# @param tables A list of data.frames or `topic_table` objects.
# @param topic_cols A list of their topic columns (or `NULL` for none;
#   ignored for elements that are already `topic_table` objects).
# @param page Typst source lines written before everything (the page setup).
# @param asked,limit `page` and `limit` arguments of `topic_table_page_open()`.
# @param between Typst source lines written after each table, inside the
#   wrapper (a footnote).
# @param captioned Whether each table is in a figure with a caption; `FALSE`
#   writes each table's slot alone in the wrapper's body.
# @param rules The figure rules (see `.typst_figure_rules()`).
# @param captions The tables' captions.
# @returns A character vector of Typst source lines.
typst_page_document <- function(tables, topic_cols = NULL, page = "#set page(paper: \"us-letter\", margin: 1in)",
                                asked = "auto", limit = NULL, between = character(0), size = "10pt", captioned = TRUE,
                                rules = .typst_figure_rules(), captions = sprintf("Table %d", seq_along(tables))) {
  c(
    page,
    sprintf("#set text(size: %s)", size),
    rules,
    "Text before the tables.",
    "",
    typst_page_wrapper(tables, topic_cols, asked = asked, limit = limit, between = between, captioned = captioned, captions = captions),
    "Text after the tables."
  )
}

# One page wrapper of tables, as `typst_page_document()` writes it; a
# document can hold several, one after another.
#
# @inheritParams typst_page_document
# @param labels The tables' labels, unique in the document.
# @returns A character vector of Typst source lines.
typst_page_wrapper <- function(tables, topic_cols = NULL, asked = "auto", limit = NULL, between = character(0), captioned = TRUE,
                               captions = sprintf("Table %d", seq_along(tables)), labels = sprintf("tbl-%d", seq_along(tables))) {
  if (is.null(topic_cols)) topic_cols <- rep(list(character(0)), length(tables))
  parts <- lapply(seq_along(tables), function(i) {
    if (inherits(tables[[i]], "topic_table")) {
      tt <- tables[[i]]
      if (is.null(tt$caption) && !is.null(captions[[i]])) tt$caption <- resolve_typst_caption(captions[[i]])
      .typst_table_parts(tt)
    } else {
      .typst_table_parts(topic_table(tables[[i]], topic_cols[[i]], caption = captions[[i]]))
    }
  })
  opts <- topictable_options(page_orientation = asked, page_limit = limit)
  limit_str <- if (is.null(opts$page$limit)) "auto" else .format_number(opts$page$limit)
  c(
    .typst_page_open(parts, as.list(labels), opts$page$orientation, limit_str),
    unlist(lapply(seq_along(tables), typst_page_slot_lines, captions = captions, between = between, captioned = captioned)),
    .typst_page_close()
  )
}

# The `i`-th table's slot in a wrapper (see `typst_page_wrapper()`): in a
# breakable figure with its caption, or alone; then `between`.
typst_page_slot_lines <- function(i, captions, between, captioned) {
  slot <- if (captioned) {
    c(
      sprintf("#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [%s]), [", captions[[i]]),
      .typst_page_slot(i),
      "])"
    )
  } else {
    c("", .typst_page_slot(i), "")
  }
  c(slot, between)
}

# The page that lists what each wrapper of a document decided (see
# `topictable-page-record` in `inst/typst/topictable-page.typ`), one word per
# fact, for `compile_typst_pages()`.
typst_pages_page <- c(
  "#set page(width: auto, height: auto, margin: 1cm, columns: 1, flipped: false)",
  "#context for (index, record) in query(<topictable-page>).enumerate(start: 1) {",
  "  for (k, t) in record.value.tables.enumerate(start: 1) {",
  "    [#(\"W\" + str(index) + \"-\" + str(k) + \"=\" + record.value.asked + \"/\" + str(record.value.step) + \"/\"",
  "      + record.value.orientation + \"/\" + str(t.form) + \"/\" + repr(t.overruns) + \"/\" + repr(record.value.one-page))]",
  "    linebreak()",
  "  }",
  "}"
)

# Compile a document, and read what its page wrappers decided. A compiler
# warning or error fails the test.
#
# @returns A list of `pages` (`pdftools::pdf_data()` of the document's own
#   pages) and `decisions`: a data.frame with a row for each table of each
#   wrapper: `wrapper`, `table`, `asked`, `step`, `orientation`, `form`,
#   `overruns` ("true", "false" or "none") and `one_page` (whether step 1
#   was taken because the tables fit one page).
compile_typst_pages <- function(lines) {
  compiled <- compile_typst(c(lines, typst_pages_page))
  expect_silent_typst_compile(compiled)
  n_pages <- length(compiled$pages)
  said <- compiled$pages[[n_pages]]$text
  pattern <- "^W([0-9]+)-([0-9]+)=([a-z]+)/([0-9])/([a-z]+)/([0-9]+)/([a-z]+)/([a-z]+)$"
  expect_true(all(grepl(pattern, said)))
  list(
    pages = compiled$pages[-n_pages],
    landscape = compiled$landscape[-n_pages],
    decisions = data.frame(
      wrapper = as.integer(sub(pattern, "\\1", said)),
      table = as.integer(sub(pattern, "\\2", said)),
      asked = sub(pattern, "\\3", said),
      step = as.integer(sub(pattern, "\\4", said)),
      orientation = sub(pattern, "\\5", said),
      form = as.integer(sub(pattern, "\\6", said)),
      overruns = sub(pattern, "\\7", said),
      one_page = sub(pattern, "\\8", said) == "true"
    )
  )
}

# Whether each page that has any of `ids` among its words is landscape.
#
# @param compiled The result of `compile_typst_pages()` (or of
#   `compile_typst()`).
table_landscape <- function(compiled, ids) {
  on <- vapply(compiled$pages, function(page) any(page$text %in% ids), logical(1))
  compiled$landscape[on]
}
