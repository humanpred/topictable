test_that("a table's source is its definitions and its call, written as topic_table() writes it", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), Subject = sprintf("S%d", 1:6), x = 1:6)
  for (layout in list("column", "header", "auto", c("header", "column"))) {
    for (topics in list(character(0), c("Part", "Subject"))) {
      topic_layout <- if (length(topics)) layout else "column"
      parts <- .typst_table_parts(topic_table(d, topics, caption = "Listing", topic_layout = topic_layout))
      expect_identical(
        typst_block_lines(topic_table(d, topics, caption = "Listing", topic_layout = topic_layout)),
        c("```{=typst}", parts$defs, parts$call, "```")
      )
    }
  }
})

test_that("the facts a page wrapper reads of a table are its forms, columns and words", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), Subject = sprintf("S%d", 1:6), `x y` = 1:6, check.names = FALSE)
  m <- .typst_table_parts(topic_table(d, c("Part", "Subject"), topic_layout = "auto"))$member
  expect_identical(m[c("n_topic", "first", "last", "auto", "rows")], list(n_topic = 2L, first = 0L, last = 2L, auto = TRUE, rows = 6L))
  expect_identical(m$topic_cols, c("Part", "Subject"))
  expect_identical(m$data_cols, "x y")
  expect_identical(m$data_words, "([1], [2], [3], [4], [5], [6],)")
  # Every column's header words, strong as the header writes them, and the
  # words of each topic column's values in a heading line.
  expect_identical(m$head_words, c("([*Part*],)", "([*Subject*],)", "([*x*], [*y*],)"))
  expect_identical(m$line_words, c("([*A*], [*B*],)", "([*S1*], [*S2*], [*S3*], [*S4*], [*S5*], [*S6*],)"))
  # A raw column's cells are markup: only its header's words.
  raw <- data.frame(a = c("#strong[one two]", "x"), b = 1:2)
  expect_identical(.typst_table_parts(topic_table(raw, raw_cols = "a"))$member$data_words[[1]], "()")
  # A layout given is one form; a table whose every column is a topic
  # column keeps the innermost one a column.
  expect_identical(.typst_table_parts(topic_table(d, c("Part", "Subject"), topic_layout = c("header", "column")))$member[c("first", "last")], list(first = 1L, last = 1L))
  topics_only <- d[1:2]
  expect_identical(.typst_table_parts(topic_table(topics_only, c("Part", "Subject"), topic_layout = "auto"))$member[c("first", "last")], list(first = 0L, last = 1L))
  # Without rows or topic columns the table is plain, and its columns are the
  # topic columns not in a heading line, then the others.
  plain <- .typst_table_parts(topic_table(d[0, ], c("Part", "Subject"), topic_layout = c("header", "column")))$member
  expect_identical(plain[c("n_topic", "first", "last")], list(n_topic = 0L, first = 0L, last = 0L))
  expect_identical(plain$data_cols, c("Subject", "x y"))
})

test_that("a plain table's member binds the table and writes it as it is", {
  d <- data.frame(a = c("x y", "z"), n = c(1.5, -2))
  expect_identical(
    .typst_page_member(.typst_table_parts(topic_table(d, caption = "T")), "m", "tbl-t"),
    c(
      "#let m = {",
      "  let whole = table(",
      "    columns: 2,",
      "    align: (left, right,),",
      "    stroke: none,",
      "    table.header(repeat: true, table.hline(), [*a*], [*n*], table.hline(),),",
      "    [x y], [1.5],",
      "    [z], [\\u{2212}2],",
      "    table.hline(),",
      "  )",
      "  (",
      "    whole: form => whole, topics: 0, first: 0, last: 0, topic-words: (), topic-values: (),",
      "    word-width: topictable-page-word-width,",
      "    data-words: (([x], [y], [z],), ([1.5], [\\u{2212}2],),),",
      "    head-words: (([*a*],), ([*n*],),),",
      "    line-words: (),",
      "    names: (\"a\", \"n\",),",
      "    caption: \"T\", label: \"tbl-t\",",
      "    write: decision => whole,",
      "  )",
      "}"
    )
  )
  expect_true("    caption: none, label: none," %in% .typst_page_member(.typst_table_parts(topic_table(d)), "m"))
})

test_that("a topic table's member binds its own definitions and writes it in the form decided", {
  d <- data.frame(Part = rep(c("A", "B"), each = 3), x = 1:6)
  parts <- .typst_table_parts(topic_table(d, "Part", topic_layout = "auto"))
  member <- .typst_page_member(parts, "m")
  # Each definition, as the table has it at the top level, is a `let` in the
  # member's block.
  inner <- member[seq(2, which(member == "  (") - 1)]
  expect_identical(inner, paste0("  ", sub("^#let ", "let ", parts$defs)))
  expect_false(any(grepl("^ *#", inner[grepl("^  let ", inner)])))
  expect_identical(member[[1]], "#let m = {")
  expect_identical(
    member[seq(which(member == "  (") + 1, which(member == "    write: decision => {") - 1)],
    c(
      "    whole: form => topictable-topic-table(",
      "      form, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain,",
      "    ),",
      "    topics: 1, first: 0, last: 1, word-width: topictable-topic-word-width,",
      "    topic-words: topictable-topic-words, topic-values: topictable-topic-values,",
      "    data-words: (([1], [2], [3], [4], [5], [6],),),",
      "    head-words: (([*Part*],), ([*x*],),),",
      "    line-words: (([*A*], [*B*],),),",
      "    names: (\"Part\", \"x\",),",
      "    caption: none, label: none,"
    )
  )
  # A table that can have no topic column as a column has no words for one.
  expect_true("    topic-words: (), topic-values: topictable-topic-values," %in% .typst_page_member(.typst_table_parts(topic_table(d, "Part", topic_layout = "header")), "m"))
})

test_that("a member's call writes the decided form, and plain cells for a topic column in the last resort", {
  m <- list(
    n_topic = 2L, first = 0L, last = 2L, auto = TRUE, asked = rep("auto", 2), rows = 7L,
    marked_lines = TRUE, asks = TRUE, caption = "L"
  )
  expect_identical(
    .typst_page_member_call(m),
    c(
      "topictable-topic-guard(layout(size => context {",
      "  let form = decision.form",
      "  let strict = not decision.at(\"lenient\", default: false)",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 7)",
      "  let claim = topictable-topic-width(topictable-topic-table(",
      "    form,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-claim,",
      "    topictable-topic-line-claim,",
      "  )) <= size.width",
      "  let cols = if strict { topictable-topic-narrow(form, size.width, topictable-topic-head.with(claim: claim), if claim { topictable-topic-line-claim } else { topictable-topic-plain }) }",
      "  let plan = if strict { topictable-topic-plan(form, size.width, cols, if claim { topictable-topic-line-claim } else { topictable-topic-plain }) }",
      "  [#metadata((caption: \"L\", asked: (\"auto\",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    form,",
      "    if strict { topictable-topic-first } else { topictable-topic-plain },",
      "    if strict { topictable-topic-more } else { topictable-topic-plain },",
      "    if strict { topictable-topic-head.with(claim: claim) } else { topictable-topic-plain },",
      "    topictable-topic-line.with(id, claim: claim),",
      "    starts: if strict { starts } else { () },",
      "    mark: if strict { topictable-topic-mark.with(id) } else { topictable-topic-plain },",
      "    plan: plan,",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}))"
    )
  )
  # With topic_keep = FALSE, no plan is computed or passed.
  m_no_keep <- utils::modifyList(m, list(topic_keep = FALSE))
  expect_false(any(grepl("topictable-topic-plan", .typst_page_member_call(m_no_keep), fixed = TRUE)))
  expect_false(any(grepl("plan:", .typst_page_member_call(m_no_keep), fixed = TRUE)))
  # Every topic column in the heading line, given, without asking for room.
  m2 <- utils::modifyList(m, list(first = 2L, last = 2L, auto = FALSE, asked = c("header", "header"), asks = FALSE))
  m2$caption <- NULL
  expect_identical(
    .typst_page_member_call(m2),
    c(
      "topictable-topic-guard(layout(size => context {",
      "  let form = decision.form",
      "  let strict = not decision.at(\"lenient\", default: false)",
      "  let id = here()",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    form,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-line.with(id),",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}))"
    )
  )
})

test_that("a member written with a decision is the table in that form, and in the last resort is never refused", {
  skip_typst_compile_tests()
  d <- data.frame(Part = rep(c("A", "B"), each = 12), Subject = rep(sprintf("S%02d", 1:6), each = 4), x = 1:24, id = sprintf("r%03d", 1:24))
  member <- .typst_page_member(.typst_table_parts(topic_table(d, c("Part", "Subject"), topic_layout = "auto")), "m")
  page <- c("#set page(width: 10cm, height: 7cm, margin: 0.8cm)", "#set text(size: 9pt)")
  written <- function(decision) {
    compiled <- compile_typst(c(page, member, sprintf("#(m.write)(%s)", decision)))
    expect_silent_typst_compile(compiled)
    compiled$pages
  }
  # Each form is the table the layout of that form gives, word for word.
  for (form in 0:2) {
    alone <- compile_typst(c(page, typst_table_source(d, c("Part", "Subject"), topic_layout = rep(c("header", "column"), c(form, 2 - form)))))
    expect_silent_typst_compile(alone)
    expect_identical(word_places(written(sprintf("(form: %d)", form))), word_places(alone$pages))
  }
  # The last resort writes the topic columns that are columns with plain
  # spanning cells: each group shows its value once, and nothing is checked.
  narrow <- data.frame(Subject = rep(c("Averyveryverylongsubjectname", "B"), each = 3), id = sprintf("r%d", 1:6))
  member <- .typst_page_member(.typst_table_parts(topic_table(narrow, "Subject", topic_layout = "auto")), "m")
  refused <- compile_typst(c("#set page(width: 3cm, height: 6cm, margin: 0.5cm)", member, "#(m.write)((form: 0))"))
  expect_true(refused$status != 0L)
  lenient <- compile_typst(c("#set page(width: 3cm, height: 6cm, margin: 0.5cm)", member, "#(m.write)((form: 0, lenient: true))"))
  expect_silent_typst_compile(lenient)
  expect_identical(sum(unlist(lapply(lenient$pages, function(p) p$text)) == "B"), 1L)
})

# Tables whose decisions on a US letter page with 1in margins (text 6.5in
# by 9in in portrait) and 10pt text are known: their column widths are
# made of long words and numbers that do not wrap.
page_fixture <- function(kind, n = 30) {
  id <- sprintf("r%03d", seq_len(n))
  numbers <- function(k, scale) {
    as.data.frame(stats::setNames(lapply(seq_len(k), function(j) round(scale * cos(seq_len(n) * j), 1)), sprintf("v%02d", seq_len(k))))
  }
  long_group <- rep(sprintf("Agroupwithanameofmanyletters%sx%d", strrep("q", 30), 1:3), each = 10)[seq_len(n)]
  d <- switch(kind,
    # one line per row, narrow: portrait
    narrow = data.frame(Subject = rep(sprintf("S%02d", 1:6), each = 5)[seq_len(n)], x = seq_len(n), id = id),
    # eleven numbers: too wide for portrait, which a number cannot wrap to
    numbers = cbind(data.frame(id = id), numbers(11, 1e4)),
    # a long group name and ten numbers: as a column too wide even for
    # landscape, in the heading line narrow enough for portrait
    heading = cbind(data.frame(Group = long_group), numbers(10, 1e3), data.frame(id = id)),
    # the same with thirteen numbers: in the heading line only in landscape
    heading_wide = cbind(data.frame(Group = long_group), numbers(13, 1e3), data.frame(id = id)),
    # sixteen wide numbers: too wide for anything
    wide = cbind(data.frame(Group = rep(c("A", "B"), each = n / 2)), numbers(16, 1e5), data.frame(id = id))
  )
  topics <- intersect(c("Subject", "Group"), names(d))
  tt <- topic_table(d, topic_cols = topics, topic_layout = if (length(topics)) "auto" else "column")
  list(d = d, topics = topics, tt = tt)
}
page_letter <- "#set page(paper: \"us-letter\", margin: 1in)"

test_that("a wrapper takes the first step its tables pass, in order", {
  skip_typst_compile_tests()
  expected <- data.frame(
    kind = c("narrow", "numbers", "heading", "heading_wide", "wide"),
    step = c(1L, 2L, 3L, 4L, 5L),
    orientation = c("portrait", "landscape", "portrait", "landscape", "landscape"),
    form = c(0L, 0L, 1L, 1L, 1L),
    overruns = c("false", "false", "false", "false", "true")
  )
  for (i in seq_len(nrow(expected))) {
    fx <- page_fixture(expected$kind[[i]])
    res <- compile_typst_pages(typst_page_document(list(fx$tt), page = page_letter))
    expect_identical(
      res$decisions[c("step", "orientation", "form", "overruns")],
      expected[i, c("step", "orientation", "form", "overruns")],
      ignore_attr = TRUE
    )
    # Every page with the table's rows has the orientation decided, and the
    # document is, word for word and place for place, the one with the table
    # forced to the decided form on a page of the decided orientation. (The
    # last resort here leaves no topic column a column, so its plain cells
    # are the forced form's.)
    landscape <- expected$orientation[[i]] == "landscape"
    expect_true(all(table_landscape(res, fx$d$id) == landscape))
    figure <- c(
      "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [Table 1]), [",
      typst_table_source(fx$d, fx$topics, topic_layout = if (length(fx$topics)) form_layout(expected$form[[i]], 1L) else "column"),
      "])"
    )
    alone <- compile_typst(c(
      page_letter, "#set text(size: 10pt)", .typst_figure_rules(), "Text before the tables.", "",
      if (landscape) c("#page(flipped: true)[", figure, "]") else figure,
      "Text after the tables."
    ))
    expect_silent_typst_compile(alone)
    expect_identical(word_places(res$pages), word_places(alone$pages))
    expect_identical(res$landscape, alone$landscape)
  }
})

# A table with a note on some rows, which wraps on a portrait page.
notes_table <- function(n = 40, share = 4, words = 18, seed_words = 7) {
  lorem <- strsplit("lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor", " ")[[1]]
  note <- vapply(seq_len(n), function(i) {
    if (i %% share != 0) return("")
    paste(rep(lorem, 4)[seq_len(4 + (i * seed_words) %% words)], collapse = " ")
  }, "")
  data.frame(
    Subject = rep(sprintf("S%02d", seq_len(n / 5)), each = 5), a = seq_len(n), b = round(seq_len(n) * 3.7, 1),
    note = note, id = sprintf("r%03d", seq_len(n))
  )
}

# What the wrapper's functions measure of each table, against the whole
# table measured: the height and whether it fits, at the text width of the
# page as it is and flipped. One line per table and page.
measure_lines <- function(n_members) {
  c(
    "#pagebreak()",
    "#context for (k, m) in members.enumerate(start: 1) {",
    "  let p = topictable-page-prep(m, m.first)",
    "  for (side, area) in ((\"home\", topictable-page-area(false)), (\"other\", topictable-page-area(true))) {",
    "    let tried = topictable-page-try(m, p, m.first, area, height: true)",
    "    let whole = measure(width: area.width, p.whole).height",
    "    let probe = topictable-page-probe-fits(m, m.first, area)",
    "    [#(\"M\" + str(k) + \"-\" + side + \"=\" + repr(p.staged) + \"/\" + str(calc.round(tried.height.pt(), digits: 3)) + \"/\"",
    "      + str(calc.round(whole.pt(), digits: 3)) + \"/\" + repr(tried.fits) + \"/\" + repr(probe))]",
    "    linebreak()",
    "  }",
    "}"
  )
}

measured <- function(tables, topic_cols, page = page_letter) {
  doc <- typst_page_document(tables, topic_cols, page = page)
  members <- sprintf("#let members = (%s)", paste0("topictable-page-member-", seq_along(tables), ",", collapse = " "))
  open <- grep("^#topictable-page\\(", doc)
  compiled <- compile_typst(c(doc[seq_len(open - 1)], members, measure_lines(length(tables))))
  expect_silent_typst_compile(compiled)
  said <- compiled$pages[[length(compiled$pages)]]$text
  pattern <- "^M([0-9]+)-(home|other)=([a-z]+)/([0-9.]+)/([0-9.]+)/([a-z]+)/([a-z]+)$"
  expect_true(all(grepl(pattern, said)))
  data.frame(
    table = as.integer(sub(pattern, "\\1", said)), side = sub(pattern, "\\2", said),
    staged = sub(pattern, "\\3", said) == "true",
    height = as.numeric(sub(pattern, "\\4", said)), whole = as.numeric(sub(pattern, "\\5", said)),
    fits = sub(pattern, "\\6", said) == "true", probe = sub(pattern, "\\7", said) == "true"
  )
}

test_that("the heights and fits the decision is made from are those of the whole table, measured", {
  skip_typst_compile_tests()
  # A grid of tables: notes of every share and length, with and without a
  # topic column, and numbers in ones that do not wrap.
  tables <- list()
  topics <- list()
  for (share in c(1, 3)) {
    for (words in c(6, 18, 40)) {
      for (topic in c(TRUE, FALSE)) {
        d <- notes_table(share = share, words = words)
        tables[[length(tables) + 1]] <- if (topic) topic_table(d, topic_cols = "Subject", topic_layout = "auto") else d
        topics[[length(topics) + 1]] <- if (topic) "Subject" else character(0)
      }
    }
  }
  for (k in c(4, 9, 12)) {
    tables[[length(tables) + 1]] <- page_fixture("numbers")$d[seq_len(k)]
    topics[[length(topics) + 1]] <- character(0)
  }
  # A column header longer than its values, which wraps in a narrow column.
  long_head <- notes_table(share = 2, words = 18)
  names(long_head)[names(long_head) == "b"] <- "A very long name of a column of numbers"
  tables[[length(tables) + 1]] <- long_head
  topics[[length(topics) + 1]] <- character(0)
  pages <- list(
    letter = page_letter,
    a4_two_columns = "#set page(paper: \"a4\", margin: (left: 10%, right: 2cm, top: 1in, bottom: 5%), columns: 2)",
    # rules of the document for the column header's row: measured there
    header_bold_small = c(page_letter, "#show table.cell.where(y: 0): set text(weight: \"bold\", size: 8pt)"),
    header_large = c(page_letter, "#show table.cell.where(y: 0): set text(size: 14pt)")
  )
  for (nm in names(pages)) {
    m <- measured(tables, topics, pages[[nm]])
    expect_true(all(m$staged), label = nm)
    expect_identical(m$height, m$whole, label = nm)
    expect_identical(m$fits, m$probe, label = nm)
  }
})

test_that("a table the decision cannot work out from its cells is measured whole, and decided as it fits", {
  skip_typst_compile_tests()
  small <- data.frame(kk = sprintf("k%d", 1:4), v = 1:4, id = sprintf("r%d", 1:4))
  numbers <- page_fixture("numbers")$d
  with_widths <- function(d) {
    topic_table(d, widths = c("2cm", rep("auto", ncol(d) - 1)))
  }
  geometric <- small
  geometric$kk <- sprintf("#table.cell(inset: 2pt)[k%d]", 1:4)
  geometric_tt <- topic_table(geometric, raw_cols = "kk")
  cases <- list(
    # a width given: the cells are read, the widths not worked out here
    list(d = with_widths(small), id = small$id, page = page_letter, staged = FALSE, step = 1L, orientation = "portrait"),
    list(d = with_widths(numbers), id = numbers$id, page = page_letter, staged = FALSE, step = 2L, orientation = "landscape"),
    # a column gutter of the document
    list(d = small, id = small$id, page = c(page_letter, "#set table(column-gutter: 4pt)"), staged = FALSE, step = 1L, orientation = "portrait"),
    list(d = numbers, id = numbers$id, page = c(page_letter, "#set table(column-gutter: 4pt)"), staged = FALSE, step = 2L, orientation = "landscape"),
    # insets of the document given by side: read, worked out and exact
    list(d = small, id = small$id, page = c(page_letter, "#set table(inset: (x: 3pt, top: 1pt, bottom: 5pt))"), staged = TRUE, step = 1L, orientation = "portrait"),
    # a raw cell with an inset of its own cannot be read: nothing of it can
    # be checked, and it stays on the home page, measured whole
    list(d = geometric_tt, id = geometric$id, page = page_letter, staged = FALSE, step = 1L, orientation = "portrait")
  )
  for (cs in cases) {
    m <- measured(list(cs$d), list(character(0)), cs$page)
    expect_identical(unique(m$staged), cs$staged)
    expect_identical(m$height, m$whole)
    expect_identical(m$fits, m$probe)
    res <- compile_typst_pages(typst_page_document(list(cs$d), page = cs$page))
    expect_identical(res$decisions[c("step", "orientation")], data.frame(step = cs$step, orientation = cs$orientation), ignore_attr = TRUE)
    expect_true(all(table_landscape(res, cs$id) == (cs$orientation == "landscape")))
  }
})

test_that("a raw cell that only styles itself is read as its body", {
  skip_typst_compile_tests()
  d <- data.frame(kk = sprintf("#table.cell(fill: yellow)[k%d]", 1:4), v = 1:4, id = sprintf("r%d", 1:4))
  tt <- topic_table(d, raw_cols = "kk")
  m <- measured(list(tt), list(character(0)))
  expect_true(all(m$staged))
  expect_identical(m$height, m$whole)
  res <- compile_typst_pages(typst_page_document(list(tt), page = page_letter))
  expect_identical(res$decisions[c("step", "orientation")], data.frame(step = 1L, orientation = "portrait"), ignore_attr = TRUE)
})

test_that("a page of automatic size is never turned, and a table on it is never refused", {
  skip_typst_compile_tests()
  heading <- page_fixture("heading")
  plain <- page_fixture("numbers")$d
  cases <- list(
    # a fixed width: the widths are checked, nothing is too tall
    list(page = "#set page(width: 9in, height: auto, margin: 1in)", step = 3L, forms = c(1L, 0L)),
    list(page = "#set page(width: 4in, height: auto, margin: 0.5in)", step = 5L, forms = c(1L, 0L)),
    # no width: nothing is too wide
    list(page = "#set page(width: auto, height: 8in, margin: 1in)", step = 1L, forms = c(0L, 0L)),
    list(page = "#set page(width: auto, height: auto, margin: 1in)", step = 1L, forms = c(0L, 0L))
  )
  for (cs in cases) {
    res <- compile_typst_pages(typst_page_document(list(heading$tt, plain), page = cs$page))
    expect_identical(res$decisions$step, rep(cs$step, 2), label = cs$page)
    expect_identical(res$decisions$orientation, rep("auto", 2))
    expect_identical(res$decisions$form, cs$forms)
    expect_true(all(c(heading$d$id, plain$id) %in% unlist(lapply(res$pages, function(p) p$text))))
  }
})

test_that("a family takes one form, the first that every member fits", {
  skip_typst_compile_tests()
  # Two tables with the same columns: a long group name, a subject, and
  # numbers. The first table's subjects are short and it would fit with
  # only the group in the heading line; the second's subject is one long
  # word, and it fits only with the subject in the line too.
  member <- function(subject, k) {
    d <- page_fixture(if (k == 10) "heading" else "heading_wide")$d
    d$Subject <- rep(subject, each = 5, length.out = nrow(d))
    d <- d[c("Group", "Subject", setdiff(names(d), c("Group", "Subject")))]
    d$id <- sprintf("%s%03d", substr(subject[[1]], 1, 2), seq_len(nrow(d)))
    topic_table(d, topic_cols = c("Group", "Subject"), topic_layout = "auto")
  }
  for (k in c(10, 13)) {
    short <- member(c("S1", "S2"), k)
    long <- member(paste0("Sx", strrep("abcdefgh", 4)), k)
    alone <- vapply(list(short, long), function(tt) {
      compile_typst_pages(typst_page_document(list(tt), page = page_letter))$decisions$form
    }, integer(1))
    expect_identical(alone, c(1L, 2L))
    res <- compile_typst_pages(typst_page_document(list(short, long), page = page_letter))
    # Ten numbers fit a portrait page (step 3), thirteen only a landscape
    # one (step 4); either way both tables have the second table's form.
    expect_identical(res$decisions$step, rep(if (k == 10) 3L else 4L, 2))
    expect_identical(res$decisions$form, c(2L, 2L))
    # And so they are written: on every page with a table's rows, no column
    # header names the group or the subject, and every subject value stands
    # in a heading line ("<group>, <subject>", which can wrap after the
    # comma), never on a line of a row.
    for (tt in list(short, long)) {
      d <- tt$x
      on <- vapply(res$pages, function(p) any(p$text %in% d$id), logical(1))
      expect_true(any(on))
      heading_words <- c(unique(d$Subject), unique(d$Group), paste0(unique(d$Group), ","), "(continued)")
      for (page in res$pages[on]) {
        expect_false(any(c("Group", "Subject") %in% page$text))
        for (y in unique(page$y[page$text %in% d$Subject])) {
          expect_true(all(line_at(page, y) %in% heading_words))
        }
      }
    }
  }
})

test_that("the wrap limit compares the table's height at the portrait and at the landscape width", {
  skip_typst_compile_tests()
  d <- notes_table(share = 3, words = 30)
  m <- measured(list(d), list(character(0)))
  ratio <- m$height[m$side == "home"] / m$height[m$side == "other"]
  expect_gt(ratio, 1)
  decide <- function(limit) {
    compile_typst_pages(typst_page_document(list(d), page = page_letter, limit = limit))$decisions
  }
  expect_identical(decide(ratio * 1.001)[c("step", "orientation")], data.frame(step = 1L, orientation = "portrait"), ignore_attr = TRUE)
  expect_identical(decide(ratio * 0.999)[c("step", "orientation")], data.frame(step = 2L, orientation = "landscape"), ignore_attr = TRUE)
  # The default is the ratio of the text heights, 9in to 6.5in here.
  expected <- if (ratio <= 9 / 6.5) "portrait" else "landscape"
  expect_identical(decide(NULL)$orientation, expected)
  # Convergence: across the boundary of the limit and of the page's width,
  # every document compiles without a word (compile_typst_pages() checks)
  # and its decision is the one its measures give.
  for (limit in ratio * c(0.98, 0.995, 1, 1.005, 1.02)) {
    expect_identical(decide(limit)$orientation, if (ratio <= limit + 1e-9) "portrait" else "landscape")
  }
  for (width in c(7.5, 8, 8.5, 9, 9.5, 10)) {
    page <- sprintf("#set page(width: %sin, height: 11in, margin: 1in)", width)
    res <- compile_typst_pages(typst_page_document(list(d), page = page))
    expect_true(all(table_landscape(res, d$id) == (res$decisions$orientation == "landscape")))
  }
})

test_that("a page asked to be portrait or landscape is that page, with the first form that fits there", {
  skip_typst_compile_tests()
  fx <- page_fixture("heading")
  for (asked in c("portrait", "landscape")) {
    res <- compile_typst_pages(typst_page_document(list(fx$tt), page = page_letter, asked = asked))
    expect_identical(res$decisions$orientation, asked)
    expect_true(all(table_landscape(res, fx$d$id) == (asked == "landscape")))
  }
  # In landscape the group is a column only where it fits: here it does not.
  expect_identical(
    compile_typst_pages(typst_page_document(list(fx$tt), page = page_letter, asked = "landscape"))$decisions$form,
    1L
  )
  # A document whose page is landscape is home: "auto" never flips it, and
  # takes the first form that fits there.
  res <- compile_typst_pages(typst_page_document(list(page_fixture("numbers")$d), page = c(page_letter, "#set page(flipped: true)")))
  expect_identical(res$decisions[c("step", "orientation")], data.frame(step = 1L, orientation = "landscape"), ignore_attr = TRUE)
  expect_true(all(res$landscape))
})

test_that("the tables of one wrapper decide once, together", {
  skip_typst_compile_tests()
  # Four tables with the same columns: alone, the three with short notes stay
  # portrait, and the one with a note of a word too long for the column a
  # portrait page gives it goes landscape.
  members <- list(
    notes_table(share = 5, words = 6), notes_table(share = 7, words = 5),
    notes_table(share = 4, words = 6), notes_table(share = 6, words = 6)
  )
  members[[3]]$note[[8]] <- paste("see", strrep("verylongword", 6))
  for (i in seq_along(members)) members[[i]]$id <- sprintf("m%dr%03d", i, seq_len(nrow(members[[i]])))
  alone <- vapply(members, function(d) {
    compile_typst_pages(typst_page_document(list(d), page = page_letter))$decisions$orientation
  }, character(1))
  expect_identical(alone, c("portrait", "portrait", "landscape", "portrait"))
  res <- compile_typst_pages(typst_page_document(members, page = page_letter, between = "#block[A footnote.]"))
  expect_identical(res$decisions$orientation, rep("landscape", 4))
  expect_identical(res$decisions$step, rep(2L, 4))
  for (d in members) expect_true(all(table_landscape(res, d$id)))
  # The footnotes are inside the wrapper, on its pages.
  footnote_pages <- which(vapply(res$pages, function(p) "footnote." %in% p$text, logical(1)))
  expect_true(all(res$landscape[footnote_pages]))
})

test_that("a wrapper inside a container is Typst's compile error when it flips the page, and nothing when it does not", {
  skip_typst_compile_tests()
  inside <- function(d) {
    doc <- typst_page_document(list(d), page = page_letter)
    open <- grep("^#topictable-page\\(", doc)
    close <- max(which(doc == "]"))
    compile_typst(c(doc[seq_len(open - 1)], "#block[", doc[open:close], "]", doc[-seq_len(close)]))
  }
  portrait <- inside(page_fixture("narrow")$d)
  expect_silent_typst_compile(portrait)
  landscape <- inside(page_fixture("numbers")$d)
  expect_true(landscape$status != 0L)
  expect_match(paste(landscape$output, collapse = " "), "not allowed inside of containers")
})

test_that("the page settings of a page wrapper are checked, with errors that say what is allowed", {
  t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
  for (orientation in c("auto", "portrait", "landscape")) {
    out <- topic_table_page_open(list(t1), page_orientation = orientation)
    expect_identical(
      out[startsWith(out, "#topictable-page(")],
      sprintf("#topictable-page((topictable-page-member-1,), asked: \"%s\", limit: auto)[", orientation)
    )
  }
  expect_identical(topic_table_page_open(list(t1), page_orientation = NULL), topic_table_page_open(list(t1)))
  for (bad in list("none", "Auto", c("auto", "portrait"), NA_character_, 1, TRUE)) {
    expect_error(
      topic_table_page_open(list(t1), page_orientation = bad),
      class = "topictable_error_page_orientation"
    )
  }
  expect_identical(
    topic_table_page_open(list(t1), page_limit = NULL)[startsWith(topic_table_page_open(list(t1), page_limit = NULL), "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)["
  )
  expect_identical(
    topic_table_page_open(list(t1), page_limit = NA)[startsWith(topic_table_page_open(list(t1), page_limit = NA), "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)["
  )
  out_15 <- topic_table_page_open(list(t1), page_limit = 1.5)
  expect_identical(
    out_15[startsWith(out_15, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: 1.5)["
  )
  out_2 <- topic_table_page_open(list(t1), page_limit = 2L)
  expect_identical(
    out_2[startsWith(out_2, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: 2)["
  )
  for (bad in list(0, -1, Inf, NaN, c(1, 2), "1.4")) {
    expect_error(
      topic_table_page_open(list(t1), page_limit = bad),
      class = "topictable_error_page_limit"
    )
  }
})

test_that("topic_table_page_open, slot, and close emit the page wrapper and validate their inputs", {
  t1 <- topic_table(data.frame(Arm = c("A", "A", "B"), v = 1:3), topic_cols = "Arm", caption = "First table")
  t2 <- topic_table(data.frame(Arm = c("C", "D"), v = 4:5), topic_cols = "Arm", caption = "Second table")
  out <- topic_table_page_open(list(t1, t2), labels = c("tbl-first", "tbl-second"), page_orientation = "auto", page_limit = 1.25)
  open <- which(startsWith(out, "#topictable-page("))
  expect_identical(out[open], "#topictable-page((topictable-page-member-1, topictable-page-member-2,), asked: \"auto\", limit: 1.25)[")
  expect_true(all(c("#let topictable-page-member-1 = {", "#let topictable-page-member-2 = {") %in% out[seq_len(open)]))
  expect_true(any(grepl("caption: \"First table\", label: \"tbl-first\",", out[seq_len(open)], fixed = TRUE)))
  expect_identical(topic_table_page_slot(1), "#metadata(0)<topictable-page-slot>")
  expect_identical(topic_table_page_slot(2), "#metadata(1)<topictable-page-slot>")
  expect_identical(topic_table_page_close(), "]")
  # Labels may be NULL, a character vector (with NA for none), or a list of non-empty strings, NA, or NULL.
  no_labels <- topic_table_page_open(list(t1, t2))
  expect_true(any(grepl("caption: \"First table\", label: none,", no_labels, fixed = TRUE)))
  list_labels <- topic_table_page_open(list(t1, t2), labels = list("tbl-first", NULL))
  expect_true(any(grepl("caption: \"First table\", label: \"tbl-first\",", list_labels, fixed = TRUE)))
  expect_true(any(grepl("caption: \"Second table\", label: none,", list_labels, fixed = TRUE)))
  na_labels <- topic_table_page_open(list(t1, t2), labels = c("tbl-first", NA_character_))
  expect_identical(na_labels, list_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = list("tbl-first", NA)), list_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = list("tbl-first", NA_character_)), list_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = list("tbl-first", NA_real_)), list_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = list("tbl-first", NA_integer_)), list_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = c(NA, NA)), no_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = c(NA_real_, NA_real_)), no_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = c(NA_integer_, NA_integer_)), no_labels)
  expect_identical(topic_table_page_open(list(t1, t2), labels = list(NA, NA)), no_labels)
  expect_identical(validate_page_labels(list("a", NA_real_), 2L), list("a", NULL))
  expect_identical(validate_page_labels(list(NA_integer_, "b"), 2L), list(NULL, "b"))
  expect_identical(validate_page_labels(c(NA_real_, NA_real_), 2L), list(NULL, NULL))
  expect_identical(validate_page_labels(c(NA_integer_, NA_integer_), 2L), list(NULL, NULL))
  expect_identical(validate_page_labels(c(NA, NA), 2L), list(NULL, NULL))
  expect_identical(validate_page_labels(c(NA_character_, NA_character_), 2L), list(NULL, NULL))
  expect_error(validate_page_labels(NA_real_, 2L), class = "topictable_error_labels")
  # Validation errors carry topictable_error classes.
  expect_error(topic_table_page_open(list()), class = "topictable_error_tables")
  expect_error(topic_table_page_open(t1), class = "topictable_error_tables")
  expect_error(topic_table_page_open(list(data.frame(x = 1))), class = "topictable_error_tables")
  expect_error(topic_table_page_open(list(t1, t2), labels = "tbl-only-one"), class = "topictable_error_labels")
  expect_error(topic_table_page_open(list(t1), labels = 1), class = "topictable_error_labels")
  expect_error(
    topic_table_page_open(list(t1), labels = list(1)),
    "Each element of `labels` must be a non-empty string, NA, or NULL.",
    fixed = TRUE,
    class = "topictable_error_labels"
  )
  for (blank in c("", " ", " \u00a0", "\t\n", "\u200b")) {
    expect_error(
      validate_page_labels(c("tbl-first", blank), 2L),
      "Each element of `labels` must be a non-empty string, NA, or NULL.",
      fixed = TRUE,
      class = "topictable_error_labels"
    )
    expect_error(
      validate_page_labels(list("tbl-first", blank), 2L),
      "Each element of `labels` must be a non-empty string, NA, or NULL.",
      fixed = TRUE,
      class = "topictable_error_labels"
    )
    expect_error(
      topic_table_page_open(list(t1, t2), labels = c("tbl-first", blank)),
      "Each element of `labels` must be a non-empty string, NA, or NULL.",
      fixed = TRUE,
      class = "topictable_error_labels"
    )
    expect_error(
      topic_table_page_open(list(t1, t2), labels = list("tbl-first", blank)),
      "Each element of `labels` must be a non-empty string, NA, or NULL.",
      fixed = TRUE,
      class = "topictable_error_labels"
    )
  }
  expect_error(
    topic_table_page_open(list(t1, t2), labels = c("tbl-a", "tbl-a")),
    "`labels` names a label more than once: ",
    fixed = TRUE,
    class = "topictable_error_labels"
  )
  expect_error(
    topic_table_page_open(list(t1, t2), labels = list("tbl-a", "tbl-a")),
    class = "topictable_error_labels"
  )
  expect_error(topic_table_page_open(list(t1), page_orientation = "none"), class = "topictable_error_page_orientation")
  expect_error(topic_table_page_open(list(t1), page_orientation = "Landscape"), class = "topictable_error_page_orientation")
  expect_error(topic_table_page_open(list(t1), page_limit = 0), class = "topictable_error_page_limit")
  expect_error(topic_table_page_open(list(t1), bogus = 1), class = "topictable_error_options")
  for (bad_idx in list(0, -1, 1.5, NA_real_, Inf, c(1, 2), "1")) {
    expect_error(topic_table_page_slot(bad_idx), class = "topictable_error_slot_index")
  }
})

test_that("a heading line narrower than a word of it does not fit, and overruns at the last resort", {
  skip_typst_compile_tests()
  d <- page_fixture("heading")$d
  d$Group <- rep(c(strrep("Averylongword", 25), "B", "C"), each = 10)
  tt <- topic_table(d, topic_cols = "Group", topic_layout = "auto")
  res <- compile_typst_pages(typst_page_document(list(tt), page = page_letter))
  expect_identical(res$decisions[c("step", "form", "overruns")], data.frame(step = 5L, form = 1L, overruns = "true"), ignore_attr = TRUE)
})

test_that("a rule for the column header's row that widens its text changes no decision about a topic column's words", {
  skip_typst_compile_tests()
  # A topic column's values are checked as the body shows them, by the
  # table's own check, its "auto" probe and the wrapper's decision alike; a
  # rule for the header's row does not apply to them.
  d <- data.frame(T1 = sprintf("L1%s%d", strrep("v", 6), (0:11) %/% 4))
  for (j in 1:5) d[[sprintf("Concentration%d", j)]] <- (1:12) %% 7 + j
  d$id <- sprintf("r%02d", 1:12)
  tt <- topic_table(d, topic_cols = "T1", topic_layout = "auto")
  rules <- c(
    "#show table.cell.where(y: 0): strong",
    "#show table.cell.where(y: 0): set text(weight: \"bold\")",
    "#show table.cell.where(y: 0): set text(size: 14pt)",
    "#show table.cell.where(y: 0): set text(weight: \"bold\", size: 16pt)"
  )
  for (rule in rules) {
    for (width in c(6.5, 7.5, 8.5, 10)) {
      page <- c(sprintf("#set page(width: %sin, height: 11in, margin: (x: 1.25in, y: 1.25in))", width), rule)
      # The table alone, with its own "auto" layout: it is never refused.
      expect_silent_typst_compile(compile_typst(c(page, "#set text(size: 11pt)", typst_table_source(tt))))
      # In a wrapper: never refused, and the table is the one its decided
      # form gives on a page of the decided orientation.
      res <- compile_typst_pages(typst_page_document(list(tt), page = page, size = "11pt"))
      landscape <- res$decisions$orientation == "landscape"
      figure <- c("#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [Table 1]), [", typst_table_source(d, "T1", topic_layout = form_layout(res$decisions$form, 1L)), "])")
      alone <- compile_typst(c(
        page, "#set text(size: 11pt)", .typst_figure_rules(), "Text before the tables.", "",
        if (landscape) c("#page(flipped: true)[", figure, "]") else figure, "Text after the tables."
      ))
      expect_silent_typst_compile(alone)
      expect_identical(word_places(res$pages), word_places(alone$pages))
    }
  }
})

test_that("a table with raw cells of their own size is decided on what can be read of it, and its record says it was not checked", {
  skip_typst_compile_tests()
  value <- function(j) sprintf("%s%02d", strrep("w", 16), j)
  wide <- as.data.frame(stats::setNames(lapply(1:12, function(j) rep(value(j), 6)), sprintf("c%02d", 1:12)))
  wide$id <- sprintf("r%d", 1:6)
  raw <- wide
  raw$c01 <- sprintf("#table.cell(inset: 2pt)[%s]", raw$c01)
  raw_tt <- topic_table(raw, raw_cols = "c01")
  plain <- compile_typst_pages(typst_page_document(list(wide), page = page_letter))
  decided <- compile_typst_pages(typst_page_document(list(raw_tt), page = page_letter))
  # The readable columns alone are too wide for the home page: it moves on
  # as the same table with plain cells does, and its record does not claim
  # that it was checked.
  expect_false(plain$decisions$step == 1L)
  expect_identical(decided$decisions[c("step", "orientation")], plain$decisions[c("step", "orientation")])
  expect_identical(decided$decisions$overruns, "none")
  expect_identical(plain$decisions$overruns, if (plain$decisions$step == 5L) "true" else "false")
  # A small one stays on the home page, unchecked.
  small <- data.frame(kk = sprintf("#table.cell(inset: 2pt)[k%d]", 1:4), v = 1:4, id = sprintf("r%d", 1:4))
  res <- compile_typst_pages(typst_page_document(list(topic_table(small, raw_cols = "kk")), page = page_letter))
  expect_identical(res$decisions[c("step", "orientation", "overruns")], data.frame(step = 1L, orientation = "portrait", overruns = "none"), ignore_attr = TRUE)
  # A cell that spans two rows leaves the columns of the others unknown:
  # nothing of the table can be checked, and it is taken to fit.
  spanning <- data.frame(kk = c("#table.cell(rowspan: 2)[k]", "x", "y", "z"), id = sprintf("r%d", 1:4))
  res <- compile_typst_pages(typst_page_document(list(topic_table(spanning, raw_cols = "kk")), page = page_letter))
  expect_identical(res$decisions[c("step", "overruns")], data.frame(step = 1L, overruns = "none"), ignore_attr = TRUE)
})

test_that("an orientation asked for on a page of automatic size leaves the page as it is", {
  skip_typst_compile_tests()
  fx <- page_fixture("heading")
  for (asked in c("portrait", "landscape")) {
    res <- compile_typst_pages(typst_page_document(list(fx$tt), page = "#set page(width: 9in, height: auto, margin: 1in)", asked = asked))
    expect_identical(res$decisions[c("step", "orientation", "form")], data.frame(step = 3L, orientation = "auto", form = 1L), ignore_attr = TRUE)
    expect_false(any(res$landscape[-1] != res$landscape[[1]]))
  }
})

# A short table with one long cell that wraps beside a wide unbreakable one:
# on a portrait US letter page with margins of an inch the note has about
# half the width it has on a landscape one, so the table alone is well over
# the default wrap limit.
long_note_table <- function(rows = 2, words = 60, tag = "n") {
  lorem <- strsplit("lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor", " ")[[1]]
  data.frame(
    Parameter = sprintf("P%02d", seq_len(rows)), Arm = "Referencecapsulefastedperiodtwo", Value = round(seq_len(rows) * 1.5, 1),
    Note = paste(rep(lorem, length.out = words), collapse = " "),
    id = sprintf("%s%03d", tag, seq_len(rows))
  )
}

# What the tables of a wrapper take on the home page, in points:
# `together`, as the decision measures it (the tables and what the wrapper
# writes around them); `tables`, the tables alone; and `real`, the wrapper's
# body measured with every table written in its first form, the height the
# decision stands for.
page_heights <- function(tables, page, topic_cols = NULL, between = "#block[A footnote.]", captioned = TRUE) {
  doc <- typst_page_document(tables, topic_cols, page = page, between = between, captioned = captioned)
  open <- which(startsWith(doc, "#topictable-page("))
  close <- max(which(doc == "]"))
  members <- sub(", asked.*$", "", sub("#topictable-page(", "", doc[open], fixed = TRUE))
  compiled <- compile_typst(c(
    doc[seq_len(open - 1)], "#let body = [", doc[(open + 1):close],
    sprintf("#let members = %s", members),
    "#context {",
    "  let area = topictable-page-area(false)",
    "  let tables = members.map(m => topictable-page-try(m, topictable-page-prep(m, m.first), m.first, area, height: true).height).sum()",
    "  let real = measure(width: area.width, {",
    "    show <topictable-page-slot>: it => (members.at(it.value).write)((form: members.at(it.value).first, lenient: true))",
    "    body",
    "  }).height",
    "  let pt(x) = str(calc.round(x.pt(), digits: 3))",
    "  [TOGETHER=#pt(topictable-page-together(members, area, body)) TABLES=#pt(tables) REAL=#pt(real)]",
    "}"
  ))
  expect_silent_typst_compile(compiled)
  words <- unlist(lapply(compiled$pages, function(p) p$text))
  value <- function(key) as.numeric(sub(paste0("^", key, "="), "", grep(paste0("^", key, "="), words, value = TRUE)))
  list(together = value("TOGETHER"), tables = value("TABLES"), real = value("REAL"))
}

together_height <- function(tables, page) {
  page_heights(tables, page)$together
}

test_that("tables no taller than one page together stay on the home page, whatever the wrap limit says", {
  skip_typst_compile_tests()
  d <- long_note_table()
  m <- measured(list(d), list(character(0)))
  ratio <- m$height[m$side == "home"] / m$height[m$side == "other"]
  expect_gt(ratio, 1.5)
  res <- compile_typst_pages(typst_page_document(list(d), page = page_letter, between = "#block[A footnote.]"))
  expect_identical(res$decisions[c("step", "orientation", "one_page")], data.frame(step = 1L, orientation = "portrait", one_page = TRUE), ignore_attr = TRUE)
  # The tables, their caption and footnote and the text around them: one page.
  expect_identical(length(res$pages), 1L)
  # Written as the table on the home page, word for word.
  alone <- compile_typst(c(
    page_letter, "#set text(size: 10pt)", .typst_figure_rules(), "Text before the tables.", "",
    "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [Table 1]), [", typst_table_source(d), "])",
    "#block[A footnote.]", "Text after the tables."
  ))
  expect_silent_typst_compile(alone)
  expect_identical(word_places(res$pages), word_places(alone$pages))
  expect_false(any(res$landscape))
  # An explicit limit does not turn it either.
  res <- compile_typst_pages(typst_page_document(list(d), page = page_letter, limit = 1.01))
  expect_identical(res$decisions[c("step", "one_page")], data.frame(step = 1L, one_page = TRUE), ignore_attr = TRUE)
  # The same rows repeated until the table is longer than a page: the wrap
  # limit applies and the table is turned, as before.
  long <- long_note_table(rows = 14)
  res <- compile_typst_pages(typst_page_document(list(long), page = page_letter))
  expect_identical(res$decisions[c("step", "orientation", "one_page")], data.frame(step = 2L, orientation = "landscape", one_page = FALSE), ignore_attr = TRUE)
  expect_true(all(table_landscape(res, long$id)))
  # Turned: a portrait page with the text before, the turned pages, a
  # portrait page with the text after.
  expect_identical(res$landscape, c(FALSE, TRUE, TRUE, TRUE, FALSE))
})

test_that("the one-page rule compares the tables and what is written around them with the page's whole text height", {
  skip_typst_compile_tests()
  # The page's height is set from what the tables take together, measured,
  # a little more and a little less: this test's boundary does not rest on
  # a font (the shape tests below do).
  d <- long_note_table(rows = 4)
  margin_y <- 72
  probe_page <- sprintf("#set page(width: 8.5in, height: 11in, margin: (x: 1in, y: %spt))", margin_y)
  together <- together_height(list(d), probe_page)
  expect_gt(together, 470)
  for (delta in c(5, -5)) {
    page <- sprintf("#set page(width: 8.5in, height: %spt, margin: (x: 1in, y: %spt))", together + 2 * margin_y + delta, margin_y)
    # A fixed limit, so the page's height does not move it.
    res <- compile_typst_pages(typst_page_document(list(d), page = page, limit = 1.2, between = "#block[A footnote.]"))
    if (delta > 0) {
      expect_identical(res$decisions[c("step", "one_page")], data.frame(step = 1L, one_page = TRUE), ignore_attr = TRUE)
    } else {
      expect_identical(res$decisions[c("step", "one_page")], data.frame(step = 2L, one_page = FALSE), ignore_attr = TRUE)
    }
  }
})

test_that("the one-page rule counts the tables of a wrapper together", {
  skip_typst_compile_tests()
  # Two tables, each under a page: together over a page, the wrap limit
  # applies; together under, they stay.
  big <- list(long_note_table(rows = 3, tag = "a"), long_note_table(rows = 3, tag = "b"))
  small <- list(long_note_table(rows = 1, tag = "a"), long_note_table(rows = 1, tag = "b"))
  for (one in big) expect_lt(together_height(list(one), page_letter), 648)
  expect_gt(together_height(big, page_letter), 648)
  res <- compile_typst_pages(typst_page_document(big, page = page_letter))
  expect_identical(res$decisions$step, c(2L, 2L))
  res <- compile_typst_pages(typst_page_document(small, page = page_letter))
  expect_identical(res$decisions$step, c(1L, 1L))
  expect_identical(res$decisions$one_page, c(TRUE, TRUE))
})

test_that("the one-page rule does not keep a table that does not fit the page's width, nor change a landscape page", {
  skip_typst_compile_tests()
  short_numbers <- page_fixture("numbers")$d[1:3, ]
  res <- compile_typst_pages(typst_page_document(list(short_numbers), page = page_letter))
  expect_identical(res$decisions[c("step", "orientation", "one_page")], data.frame(step = 2L, orientation = "landscape", one_page = FALSE), ignore_attr = TRUE)
  # On a page that is already landscape nothing is turned, and the rule is
  # not what keeps the table.
  res <- compile_typst_pages(typst_page_document(list(long_note_table()), page = c(page_letter, "#set page(flipped: true)")))
  expect_identical(res$decisions[c("step", "orientation", "one_page")], data.frame(step = 1L, orientation = "landscape", one_page = FALSE), ignore_attr = TRUE)
})

test_that("what the one-page rule counts is what the wrapper writes, measured with its tables in place", {
  skip_typst_compile_tests()
  # Known answer: the wrapper's body measured with every table written in
  # its first form. Within 0.5pt (a table's rows measured one way and the
  # other agree to rounding; a missing gap between a figure's body and its
  # caption would be 6.5pt per table at 10pt).
  topic <- long_note_table(rows = 3, tag = "t")
  topic$Group <- rep(c("G1", "G2"), length.out = nrow(topic))
  topic <- topic[order(topic$Group), c("Group", setdiff(names(topic), "Group"))]
  topic_tt <- topic_table(topic, topic_cols = "Group", topic_layout = "auto")
  cases <- list(
    list(tables = list(long_note_table()), between = "#block[A footnote.]"),
    list(tables = list(long_note_table(tag = "a"), long_note_table(tag = "b")), between = "#block[A footnote.]"),
    list(tables = list(long_note_table(tag = "a"), long_note_table(tag = "b")), between = character(0)),
    list(tables = list(long_note_table()), between = "#block[A footnote.]", captioned = FALSE),
    list(tables = list(topic_tt), between = "#block[A footnote.]")
  )
  for (cs in cases) {
    h <- page_heights(
      cs$tables, page_letter, topic_cols = cs$topic_cols, between = cs$between,
      captioned = if (is.null(cs$captioned)) TRUE else cs$captioned
    )
    expect_lt(abs(h$together - h$real), 0.5)
  }
})

test_that("the one-page rule counts what is written around the tables", {
  skip_typst_compile_tests()
  # The tables alone are under the page and, with long footnotes after
  # each, over it: the wrap limit applies.
  tables <- list(long_note_table(rows = 2, tag = "a"), long_note_table(rows = 2, tag = "b"))
  footnote <- sprintf("#block[%s]", paste(rep("A long footnote that takes many lines.", 30), collapse = " "))
  margin_y <- 72
  h <- page_heights(tables, sprintf("#set page(width: 8.5in, height: 11in, margin: (x: 1in, y: %spt))", margin_y), between = footnote)
  expect_gt(h$together - h$tables, 100)
  page <- sprintf("#set page(width: 8.5in, height: %spt, margin: (x: 1in, y: %spt))", (h$tables + h$together) / 2 + 2 * margin_y, margin_y)
  res <- compile_typst_pages(typst_page_document(tables, page = page, limit = 1.2, between = footnote))
  expect_identical(res$decisions$step, c(2L, 2L))
  expect_identical(res$decisions$one_page, c(FALSE, FALSE))
})

# The decisions pinned by the shape tests below (the wide listings, the
# narrow word, the last resort, the common shapes, the short table) are
# measured: they rest on the metrics of Typst's default font, Libertinus
# Serif as bundled with Typst (the tests set none), and on Typst's layout of
# the page set in `page_report`. A Typst or font upgrade that moves a shape
# across a boundary changes them; re-measure them then.

# One wide listing of `wide_listing_shapes` in its own wrapper, as a report
# prints each listing.
wide_listing_wrapper <- function(i) {
  s <- wide_listing_shapes[i, ]
  typst_page_wrapper(
    list(wide_listing(s$topics, s$topic_words, s$word_chars, s$n_num, s$upper)),
    list(paste0("Group", seq_len(s$topics))),
    captions = sprintf("Wide listing %d", i), labels = sprintf("tbl-wide-%d", i)
  )
}

# Which of `wide_listing_shapes` a failure is about.
wide_listing_info <- function(i) {
  s <- wide_listing_shapes[i, ]
  sprintf(
    "shape %d: %d topic columns of %d words of %d %s letters, %d numeric columns",
    i, s$topics, s$topic_words, s$word_chars, if (s$upper) "capital" else "lower-case", s$n_num
  )
}

test_that("wide listings of long words, each in its own wrapper, take every step, and run over only at the last resort", {
  skip_typst_compile_tests()
  # The step and the form of each shape, in the order of wide_listing_shapes.
  steps <- paste0(
    "111111111111111122112122112232112232213233213233111122111122112232112232",
    "212233213233223333223333212222212222223233223233223333223333323333323333",
    "224244224244424444424444424444424444444444444444444444444444444444444444",
    "444444444444444444444444555555555555555555555555555555555555555555555555"
  )
  forms <- paste0(
    "000000000000000000000000000020000020001022001022000000000000000020000020",
    "000032002032002233002233000000000000002033002033002233002233102233102233",
    "001011001011101122101122102232102232112233112233112233112233112233112233",
    "112233112233112233112233112233112233112233112233112233112233112233112233"
  )
  step <- as.integer(strsplit(steps, "", fixed = TRUE)[[1]])
  form <- as.integer(strsplit(forms, "", fixed = TRUE)[[1]])
  expect_identical(as.vector(table(step)), c(41L, 66L, 47L, 86L, 48L))
  orientation <- c("portrait", "landscape", "portrait", "landscape", "landscape")
  # Twelve wrappers to a document: one document of all 288 takes about 12 GB
  # to compile, twelve well under 1 GB.
  n <- nrow(wide_listing_shapes)
  for (chunk in split(seq_len(n), (seq_len(n) - 1L) %/% 12L)) {
    res <- compile_typst_pages(c(page_report, unlist(lapply(chunk, wide_listing_wrapper))))
    for (k in seq_along(chunk)) {
      i <- chunk[[k]]
      expect_identical(
        res$decisions[k, c("wrapper", "step", "orientation", "form", "overruns")],
        data.frame(
          wrapper = k, step = step[[i]], orientation = orientation[[step[[i]]]], form = form[[i]],
          overruns = if (step[[i]] == 5L) "true" else "false"
        ),
        ignore_attr = TRUE,
        info = wide_listing_info(i)
      )
    }
  }
})

test_that("a topic column narrower than a word of its values is laid out by a wrapper in every layout, without running over", {
  skip_typst_compile_tests()
  d <- data.frame(Grouped = rep("AAAAAAAAAAAAAAz0", 2), Parameter = c(dotted_names[[2]], "cmax"))
  for (j in 1:8) d[[sprintf("C%02d", j)]] <- "x"
  doc <- page_report
  for (layout in c("auto", "column", "header")) {
    tt <- topic_table(d, topic_cols = "Grouped", topic_labels = TRUE, topic_layout = layout, raw_cols = "Parameter")
    doc <- c(doc, typst_page_wrapper(list(tt), captions = sprintf("Narrow word, %s", layout), labels = sprintf("tbl-narrow-%s", layout)))
  }
  res <- compile_typst_pages(doc)
  # As a column, the topic column needs the landscape page's width; in the
  # heading line, it is set on the portrait page.
  expect_identical(
    res$decisions[c("asked", "step", "orientation", "form", "overruns")],
    data.frame(asked = "auto", step = c(2L, 2L, 1L), orientation = c("landscape", "landscape", "portrait"), form = c(0L, 0L, 1L), overruns = "false"),
    ignore_attr = TRUE
  )
})

test_that("a column layout too wide for any page is the last resort in a wrapper, and refused outside one", {
  skip_typst_compile_tests()
  wide <- shape_table(80, shape_spec(
    c("topic", "topic", "topic", "name", "num", "num", "num", "num", "text"),
    c(8, 9, 7, 9, 6, 6, 6, 6, 4), c(20, 20, 20, 19, 8, 8, 8, 8, 6),
    levels = c(2, 4, 8, NA, NA, NA, NA, NA, NA), share = c(1, 1, 1, 0.5, 1, 1, 1, 1, 1)
  ))
  layouts <- list("auto", "column", c("header", "header", "column"))
  doc <- page_report
  for (k in seq_along(layouts)) {
    tt <- topic_table(
      wide$d, topic_cols = wide$topics, topic_labels = wide$topic_labels,
      topic_layout = layouts[[k]], raw_cols = wide$raw_cols
    )
    doc <- c(doc, typst_page_wrapper(list(tt), captions = sprintf("Wide %d", k), labels = sprintf("tbl-wide-%d", k)))
  }
  res <- compile_typst_pages(doc)
  # "auto" puts every topic column in the heading line; "column" has no form
  # that fits, so its table is set as asked, running over; two topic columns
  # in the line fit the landscape page.
  expect_identical(
    res$decisions[c("step", "orientation", "form", "overruns")],
    data.frame(step = c(3L, 5L, 2L), orientation = c("portrait", "landscape", "landscape"), form = c(3L, 0L, 2L), overruns = c("false", "true", "false")),
    ignore_attr = TRUE
  )
  refused <- compile_typst(c(
    page_report,
    typst_table_source(wide$d, wide$topics, topic_labels = wide$topic_labels, topic_layout = "column", raw_cols = wide$raw_cols)
  ))
  expect_identical(refused$status, 1L)
  expect_true(any(grepl(sprintf("the topic column \"%s\" is narrower than the longest word of its values", wide$topics[[1]]), refused$output, fixed = TRUE)))
})

test_that("tables of common shapes are decided before the last resort in every layout", {
  skip_typst_compile_tests()
  sp <- shape_spec
  long_header_spec <- sp(c("topic", "topic", "num", "num", "num"), c(4, 7, 34, 33, 35), c(1, 2, 2, 5, 5), hw = c(4, 7, 10, 10, 13), levels = c(2, 12, NA, NA, NA))
  cases <- list(
    # one topic column: portrait
    one_topic = list(
      list(n = 20, caption = 48, spec = map_spec(13)),
      list(n = 360, caption = 88, spec = sp(c("topic", "name", "num", "text"), c(7, 9, 5, 4), c(3, 19, 11, 10),
        len = c(3, 19, 11, 21), levels = c(18, NA, NA, NA), share = c(1, 0.1, 0.3, 0.65)))
    ),
    # two topic columns and a long numeric header: too wide for portrait
    # with both as columns, not with the outer in the heading line
    turning = list(
      list(n = 15, caption = 48, spec = map_spec(11)),
      list(n = 123, caption = 86, spec = listing_spec(11)),
      list(n = 123, caption = 96, spec = listing_spec(12))
    ),
    # three topic columns
    three_topics = list(
      list(n = 3, caption = 48, spec = sp(c("text", "text", "text"), c(9, 4, 11), c(7, 8, 13), len = c(7, 15, 32), share = c(1, 0.33, 1))),
      list(n = 12, caption = 71, spec = sp(c("topic", "topic", "topic", "text", "num", "text"), c(6, 6, 4, 9, 5, 4), c(1, 6, 1, 7, 8, 7),
        len = c(1, 6, 1, 7, 8, 10), levels = c(2, 4, 8, NA, NA, NA)))
    ),
    # numeric columns with long headers
    long_headers = list(
      list(n = 143, caption = 48, spec = long_header_spec),
      list(n = 143, caption = 58, spec = long_header_spec)
    ),
    # statistics, without topic columns: seven columns fit portrait, eight
    # do not
    statistics = list(
      list(n = 20, caption = 37, spec = sp(c("text", "name", "num", "num", "stat", "stat", "stat"), c(4, 9, 1, 1, 9, 17, 20), c(3, 19, 2, 2, 6, 6, 6),
        hw = c(4, 9, 1, 1, 4, 6, 9), len = c(3, 19, 2, 2, 14, 15, 12), share = c(1, 0.3, 1, 1, 1, 1, 0.95)))
    ),
    statistics_wide = list(
      list(n = 60, caption = 37, spec = sp(c("text", "text", "name", "num", "num", "stat", "stat", "stat"), c(4, 9, 9, 1, 1, 9, 17, 20), c(3, 3, 19, 1, 1, 6, 6, 6),
        hw = c(4, 9, 9, 1, 1, 4, 6, 9), len = c(3, 6, 19, 1, 1, 14, 15, 12), share = c(1, 1, 0.3, 1, 1, 1, 1, 0.95)))
    )
  )
  # For each case, the step, orientation and forms in the layouts "auto",
  # "column" and "header" (every topic column but the innermost in the
  # heading line, or the only one).
  expected <- rbind(
    data.frame(case = "one_topic", layout = c("auto", "column", "header"), step = 1L, orientation = "portrait", forms = c("0,0", "0,0", "0,1")),
    data.frame(case = "turning", layout = c("auto", "column", "header"), step = c(2L, 2L, 1L), orientation = c("landscape", "landscape", "portrait"), forms = c("0,0,0", "0,0,0", "0,1,1")),
    data.frame(case = "three_topics", layout = c("auto", "column", "header"), step = 1L, orientation = "portrait", forms = c("0,0", "0,0", "0,2")),
    data.frame(case = "long_headers", layout = c("auto", "column", "header"), step = 1L, orientation = "portrait", forms = c("0,0", "0,0", "1,1")),
    data.frame(case = "statistics", layout = c("auto", "column", "header"), step = 1L, orientation = "portrait", forms = "0"),
    data.frame(case = "statistics_wide", layout = c("auto", "column", "header"), step = 2L, orientation = "landscape", forms = "0")
  )
  for (case in names(cases)) {
    doc <- c(page_report, unlist(lapply(c("auto", "column", "header"), shape_case_wrapper, case = cases[[case]], label = case)))
    res <- compile_typst_pages(doc)
    got <- stats::aggregate(form ~ wrapper + step + orientation + overruns, res$decisions, paste, collapse = ",")
    got <- got[order(got$wrapper), ]
    want <- expected[expected$case == case, ]
    info <- sprintf("case %s, layouts auto, column, header", case)
    expect_identical(got$step, want$step, info = info)
    expect_identical(got$orientation, want$orientation, info = info)
    expect_identical(got$form, want$forms, info = info)
    expect_identical(got$overruns, rep("false", 3), info = info)
  }
})

test_that("a short table of wrapping text stays on the portrait page", {
  skip_typst_compile_tests()
  two <- shape_table(2, shape_spec(rep("text", 7), c(4, 5, 7, 5, 16, 6, 10), c(3, 9, 13, 13, 3, 15, 3),
    hw = c(4, 5, 7, 5, 6, 6, 10), len = c(3, 62, 28, 13, 11, 22, 3), piece = c(NA, NA, 8, NA, NA, 8, NA), raw = TRUE))
  one <- shape_table(1, shape_spec(rep("text", 6), c(5, 7, 5, 15, 6, 10), c(6, 11, 13, 3, 15, 2),
    hw = c(5, 7, 5, 5, 6, 10), len = c(11, 12, 13, 3, 22, 2), piece = c(NA, 6, NA, NA, 8, NA), raw = TRUE))
  res <- compile_typst_pages(c(
    page_report,
    typst_page_wrapper(list(topic_table(two$d, raw_cols = two$raw_cols)), captions = "Short table", labels = "tbl-two"),
    typst_page_wrapper(list(topic_table(one$d, raw_cols = one$raw_cols)), captions = "Short table", labels = "tbl-one")
  ))
  expect_identical(
    res$decisions[c("step", "orientation", "form", "overruns", "one_page")],
    data.frame(step = 1L, orientation = "portrait", form = 0L, overruns = "false", one_page = c(TRUE, FALSE)),
    ignore_attr = TRUE
  )
  expect_identical(res$landscape, FALSE)
})

# The caption tests below pin heights in points (the empty space before a
# table, the rows of the first of two tables) that put a caption at the foot
# of a page: like the shape tests above, they rest on the metrics of Typst's
# default font and are re-measured if an upgrade moves them.

# A table in the figure Quarto writes it in (caption at the top), after an
# empty space of `space` points, on a US letter page.
captioned_document <- function(x, topic_cols, caption, space, rules = .typst_figure_rules()) {
  c(
    page_letter, "#set text(size: 10pt)", rules, sprintf("#v(%dpt)", space),
    sprintf("#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [%s]), [", caption),
    typst_table_source(x, topic_cols),
    "])"
  )
}

# The rules without the caption kept with the first rows: what a document
# has without it.
breakable_only <- .typst_figure_rules()[["breakable"]]

# Two tables in one wrapper: the first of `k` rows, then a short one.
caption_pair <- function(k) {
  list(data.frame(Parameter = sprintf("f%03d", seq_len(k)), Value = seq_len(k)), data.frame(Parameter = sprintf("s%03d", 1:3), Value = 1:3))
}

# Whether the second table of `caption_pair()` has its caption on another
# page than its first row.
second_caption_apart <- function(k, rules) {
  res <- compile_typst_pages(typst_page_document(caption_pair(k), page = page_letter, asked = "landscape", rules = rules, captions = c("Firstcap", "Secondcap")))
  !identical(word_pages(res$pages, "Secondcap"), word_pages(res$pages, "s001"))
}

test_that("a table's caption is never left alone at the foot of a page, alone or in a wrapper", {
  skip_typst_compile_tests()
  plain <- data.frame(Parameter = sprintf("row%03d", 1:3), Value = 1:3)
  topics <- data.frame(Subject = rep(c("S001", "S002"), each = 2), Parameter = sprintf("row%03d", 1:4), Value = 1:4)
  cases <- list(list(x = plain, topics = character(0), name = "plain table"), list(x = topics, topics = "Subject", name = "topic table"))
  for (case in cases) {
    # The space leaves room for the caption at the foot of the first page,
    # and none for a row under it. Without the rule, the caption is left
    # there.
    alone <- compile_typst(captioned_document(case$x, case$topics, "Capword", 620, breakable_only))
    expect_silent_typst_compile(alone)
    expect_identical(word_pages(alone$pages, "Capword"), 1L, info = case$name)
    expect_identical(word_pages(alone$pages, "row001"), 2L, info = case$name)
    # With it, the caption is on the page of the first row, once.
    kept <- compile_typst(captioned_document(case$x, case$topics, "Capword", 620))
    expect_silent_typst_compile(kept)
    expect_identical(word_pages(kept$pages, "Capword"), 2L, info = case$name)
    expect_identical(word_pages(kept$pages, "row001"), 2L, info = case$name)
    expect_identical(count_word(kept$pages[[2]], "Capword"), 1L, info = case$name)
    # The same in a page wrapper, which decides the portrait page either way.
    page <- c(page_letter, "#v(600pt)")
    alone <- compile_typst_pages(typst_page_document(list(case$x), list(case$topics), page = page, rules = breakable_only, captions = "Capword"))
    expect_identical(c(word_pages(alone$pages, "Capword"), word_pages(alone$pages, "row001")), 1:2, info = case$name)
    kept <- compile_typst_pages(typst_page_document(list(case$x), list(case$topics), page = page, captions = "Capword"))
    expect_identical(c(word_pages(kept$pages, "Capword"), word_pages(kept$pages, "row001")), c(2L, 2L), info = case$name)
    expect_identical(kept$decisions[c("step", "orientation")], alone$decisions[c("step", "orientation")], info = case$name)
    expect_identical(kept$decisions$step, 1L, info = case$name)
  }
})

test_that("on landscape pages a table's caption stays with its first rows too", {
  skip_typst_compile_tests()
  # The second table's caption after a first table of 20 to 28 rows: at
  # 23 to 25 rows it falls at the foot of a landscape page.
  ks <- 20:28
  apart <- vapply(ks, second_caption_apart, logical(1), rules = breakable_only)
  expect_identical(ks[apart], 23:25)
  kept <- vapply(ks, second_caption_apart, logical(1), rules = .typst_figure_rules())
  expect_false(any(kept))
})

test_that("a table longer than a page still breaks, its caption once on its first page, and its continuation marks as before", {
  skip_typst_compile_tests()
  long <- data.frame(Parameter = sprintf("row%03d", 1:90), Value = 1:90)
  listing <- data.frame(Subject = rep(sprintf("S%03d", 1:9), each = 10), Parameter = sprintf("row%03d", 1:90), Value = 1:90)
  for (case in list(list(x = long, topics = character(0), name = "long table"), list(x = listing, topics = "Subject", name = "long listing"))) {
    kept <- compile_typst(captioned_document(case$x, case$topics, "Longcaption", 0))
    expect_silent_typst_compile(kept)
    expect_identical(length(kept$pages), 3L, info = case$name)
    expect_identical(word_pages(kept$pages, "Longcaption"), 1L, info = case$name)
    expect_identical(word_pages(kept$pages, "row001"), 1L, info = case$name)
    expect_identical(word_pages(kept$pages, "row090"), 3L, info = case$name)
    # Where no caption is left alone, the rule moves nothing: every word,
    # the continuation marks among them, is where it is without it.
    plain <- compile_typst(captioned_document(case$x, case$topics, "Longcaption", 0, breakable_only))
    expect_identical(word_places(kept$pages), word_places(plain$pages), info = case$name)
  }
  # Each 10-row subject fits on a page, so three subjects stay whole on each
  # of the three pages with no splits and no continuation marks.
  marks <- compile_typst(captioned_document(listing, "Subject", "Longcaption", 0))
  expect_identical(vapply(marks$pages, count_word, integer(1), word = "(continued)"), c(0L, 0L, 0L))
})

test_that("topic_table_page_open always uses a dot as the decimal separator regardless of OutDec", {
  old <- options(OutDec = ",")
  on.exit(options(old), add = TRUE)
  t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
  out <- topic_table_page_open(list(t1), page_limit = 1.5)
  expect_identical(
    out[startsWith(out, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: 1.5)["
  )
})

test_that("the page decision measures body cells inside a table and falls back to whole measurement under row-gutter", {
  skip_typst_compile_tests()
  d <- notes_table(n = 40)
  tt <- topic_table(d, topic_cols = "Subject", topic_layout = "auto")
  # Table-scoped text size rules keep staged measurement exact.
  for (rule in c("#show table: set text(size: 8pt)", "#show table: set text(size: 14pt)")) {
    m <- measured(list(d, tt), list(character(0), "Subject"), page = c(page_letter, rule))
    expect_true(all(m$staged), label = rule)
    expect_identical(m$height, m$whole, label = rule)
    expect_identical(m$fits, m$probe, label = rule)
  }
  # A row-gutter rule falls back to measuring the whole table, so height is exact.
  m_gutter <- measured(list(d), list(character(0)), page = c(page_letter, "#set table(row-gutter: 6pt)"))
  expect_true(all(!m_gutter$staged))
  expect_identical(m_gutter$height, m_gutter$whole)
  expect_identical(m_gutter$fits, m_gutter$probe)
  # A 14pt table rule decides identically to a 14pt document (portrait at 10pt, landscape at 14pt).
  nums <- page_fixture("numbers")$d[1:10]
  at_10 <- compile_typst_pages(typst_page_document(list(nums), page = page_letter, size = "10pt"))$decisions
  at_14 <- compile_typst_pages(typst_page_document(list(nums), page = page_letter, size = "14pt"))$decisions
  table_14 <- compile_typst_pages(typst_page_document(
    list(nums), page = c(page_letter, "#show table: set text(size: 14pt)"), size = "10pt"
  ))$decisions
  expect_identical(at_10[c("step", "orientation")], data.frame(step = 1L, orientation = "portrait"), ignore_attr = TRUE)
  expect_identical(at_14[c("step", "orientation")], data.frame(step = 2L, orientation = "landscape"), ignore_attr = TRUE)
  expect_identical(table_14[c("step", "orientation")], at_14[c("step", "orientation")])
})

test_that("a table with fixed widths wider than the home page moves to the flipped page or last resort", {
  skip_typst_compile_tests()
  d2 <- data.frame(a = c("x", "y"), b = c("p", "q"))
  tt2 <- topic_table(d2, widths = c("4in", "4in"))
  res2 <- compile_typst_pages(typst_page_document(list(tt2), page = page_letter))
  expect_identical(
    res2$decisions[c("step", "orientation", "overruns")],
    data.frame(step = 2L, orientation = "landscape", overruns = "false"),
    ignore_attr = TRUE
  )
  d1 <- data.frame(a = c("x", "y"))
  tt1 <- topic_table(d1, widths = "9.5in")
  res1 <- compile_typst_pages(typst_page_document(list(tt1), page = page_letter))
  expect_identical(
    res1$decisions[c("step", "orientation", "overruns")],
    data.frame(step = 5L, orientation = "landscape", overruns = "none"),
    ignore_attr = TRUE
  )
})

test_that("step 1 never leaves a fitting home page for a flipped page the table does not fit", {
  skip_typst_compile_tests()
  lorem <- strsplit("lorem ipsum dolor sit amet consectetur adipiscing elit sed do eiusmod tempor", " ")[[1]]
  d <- data.frame(
    Topic = rep(paste(rep(lorem, length.out = 270), collapse = " "), 3),
    id = c("r1", "r2", "r3")
  )
  tt <- topic_table(d, topic_cols = "Topic", topic_layout = "column")
  page <- "#set page(paper: \"us-letter\", margin: (x: 0.5in, y: 3.5in))"
  m <- measured(list(tt), list("Topic"), page = page)
  expect_identical(m$fits, c(TRUE, FALSE))
  expect_gt(m$height[m$side == "home"], m$height[m$side == "other"])
  res <- compile_typst_pages(typst_page_document(list(tt), page = page, limit = 1))
  expect_identical(
    res$decisions[c("step", "orientation", "one_page")],
    data.frame(step = 1L, orientation = "portrait", one_page = FALSE),
    ignore_attr = TRUE
  )
})

test_that("topictable-page-overruns compares a heading line against the area width, not the data columns' sum", {
  skip_typst_compile_tests()
  d <- data.frame(Topic = rep("Supercalifragilistic", 2), a = c("x", "y"))
  tt <- topic_table(d, topic_cols = "Topic", topic_layout = "header")
  # Directly on a 380pt text area: Typst widens the table to hold the heading line, so it does not overrun.
  page <- "#set page(width: 420pt, height: 300pt, margin: 20pt)"
  doc <- typst_page_document(list(tt), page = page)
  open <- grep("^#topictable-page\\(", doc)
  compiled <- compile_typst(c(
    doc[seq_len(open - 1)],
    "#context [OVERRUNS=#repr(topictable-page-overruns(topictable-page-member-1, 1, topictable-page-area(false)))]"
  ))
  expect_silent_typst_compile(compiled)
  expect_true("OVERRUNS=false" %in% compiled$pages[[1]]$text)
  # In a wrapper forced to the last resort by another wide table, the heading-line table records overruns: false.
  wide <- page_fixture("wide")$tt
  res <- compile_typst_pages(typst_page_document(list(tt, wide), page = page_letter))
  expect_identical(res$decisions$step, c(5L, 5L))
  expect_identical(res$decisions$overruns, c("false", "true"))
})

test_that("page and figure options keep the session value for NULL and clear or reset it for NA", {
  old <- options(topictable.options = topictable_options(page_limit = 3, figure_caption_position = "bottom"))
  on.exit(options(old), add = TRUE)
  t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
  kept <- topic_table_page_open(list(t1), page_limit = NULL)
  cleared <- topic_table_page_open(list(t1), page_limit = NA)
  expect_identical(
    kept[startsWith(kept, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: 3)["
  )
  expect_identical(
    cleared[startsWith(cleared, "#topictable-page(")],
    "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)["
  )
  sticky_bottom <- "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: true)"
  sticky_top <- "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)"
  expect_identical(unname(typst_figure_rules(figure_caption_position = NULL)[["caption_sticky"]]), sticky_bottom)
  expect_identical(unname(typst_figure_rules(figure = NA)[["caption_sticky"]]), sticky_top)
})

test_that("topic_table_page_open names the fix for a single table and refuses options that are not page options", {
  tt <- topic_table(data.frame(n = 1:2))
  expect_error(topic_table_page_open(tt), regexp = "put a single table in `list()`", fixed = TRUE, class = "topictable_error_tables")
  expect_error(topic_table_page_open(list(tt), topic_layout = "auto"), class = "topictable_error_disallowed")
  expect_error(topic_table_page_open(list(tt), figure_breakable = FALSE), class = "topictable_error_disallowed")
  expect_identical(
    topic_table_page_open(list(tt), options = topictable_options(topic_layout = "auto")),
    topic_table_page_open(list(tt))
  )
})
