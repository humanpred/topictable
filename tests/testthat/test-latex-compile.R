latex_listing <- expand.grid(Time = 1:9, Subject = sprintf("S%02d", 1:8), Site = c("North", "South"),
  stringsAsFactors = FALSE)[3:1]
latex_listing$Value <- seq_len(nrow(latex_listing)) - 5

# The topic values printed on a page, in order.
page_topics <- function(page, pattern) {
  unlist(regmatches(page, gregexpr(pattern, page)))
}

test_that("groups stay whole, and continued topics are marked, on every page", {
  skip_latex_tests()
  out <- compile_latex(format(topic_table(latex_listing, topic_cols = c("Site", "Subject")), output = "latex"))
  expect_identical(grep("^!", out$log, value = TRUE, useBytes = TRUE), character(0))
  expect_identical(out$runs, 3L)
  expect_identical(out$files, c("t.aux", "t.log", "t.pdf", "t.tex", "topiclongtable.sty"))
  expect_identical(
    lapply(out$pages, page_topics, "S0[1-8]"),
    list(sprintf("S%02d", 1:4), sprintf("S%02d", 5:8), sprintf("S%02d", 1:4), sprintf("S%02d", 5:8))
  )
  expect_identical(
    lapply(out$pages, page_topics, "(North|South)( [(]continued[)])?"),
    list("North", "North (continued)", "South", "South (continued)")
  )
})

test_that("styled, plain and empty tables compile, and text shows as it is", {
  skip_latex_tests()
  d <- data.frame(g = c("a_b", "a_b", "~^"), v = c("50% {of} #1 & $2", "[x] <y> |z|", "*p\\q*"), w = c(-1, NA, 3))
  tables <- list(
    topic_table(d, topic_cols = "g", grid = TRUE, fill = list(stripe = "#eeeeee"), widths = c("5cm", "20%")),
    topic_table(
      d, topic_cols = "g", topic_rule = list(show = TRUE, color = "#0055aa", width = 1), header_cols = 1,
      header_fill = "#dddddd", header_align = "center", font = list(size = 9, italic = TRUE)
    ),
    topic_table(d, widths = c("1fr", "2fr", "1fr"), header_repeating = FALSE, frame = list(top = list(width = 2))),
    topic_table(d[0L, ], topic_cols = "g")
  )
  out <- compile_latex(unlist(lapply(tables, format, output = "latex")))
  expect_identical(grep("^!", out$log, value = TRUE, useBytes = TRUE), character(0))
  text <- paste(out$pages, collapse = "\n")
  for (value in c("50% {of} #1 & $2", "[x] <y> |z|", "\\q*")) {
    expect_length(gregexpr(value, text, fixed = TRUE)[[1L]], 3L)
  }
})

test_that("a missing and an empty group are two groups in the PDF", {
  skip_latex_tests()
  d <- data.frame(g = c(NA, "", "", "x"), v = 1:4)
  out <- compile_latex(format(topic_table(d, topic_cols = "g"), output = "latex"))
  expect_identical(grep("TltSetDataRow {TLT1}", out$aux, fixed = TRUE, value = TRUE), "\\TltSetDataRow {TLT1}{{1,2,0,1},{}}")
})

test_that("a table leaves the document's rule color alone and fits the page", {
  skip_latex_tests()
  tbl <- topic_table(data.frame(a = 1, b = 2), widths = c("1fr", "3fr"), grid = list(show = TRUE, color = "#00ff00"))
  out <- compile_latex(c(
    "\\makeatletter\\arrayrulecolor{red}\\let\\before\\CT@arc@", format(tbl, output = "latex"),
    "\\ifx\\before\\CT@arc@\\typeout{COLOR KEPT}\\fi"
  ))
  expect_true("COLOR KEPT" %in% out$log)
  expect_identical(grep("^(!|Overfull)", out$log, value = TRUE, useBytes = TRUE), character(0))
})

test_that("heading lines repeat with their mark, above the topic columns", {
  skip_latex_tests()
  x <- latex_listing
  x$Site <- paste("Site", x$Site)
  tbl <- topic_table(x, topic_cols = c("Site", "Subject"), topic_layout = c("header", "column"), grid = TRUE)
  out <- compile_latex(format(tbl, output = "latex"))
  expect_identical(grep("^(!|Overfull)", out$log, value = TRUE, useBytes = TRUE), character(0))
  expect_identical(
    lapply(out$pages, page_topics, "Site (North|South)( [(]continued[)])?"),
    list("Site North", "Site North (continued)", "Site South", "Site South (continued)")
  )
  expect_identical(
    lapply(out$pages, page_topics, "S0[1-8]"),
    list(sprintf("S%02d", 1:4), sprintf("S%02d", 5:8), sprintf("S%02d", 1:4), sprintf("S%02d", 5:8))
  )
})

test_that("\"auto\" moves as many topics to the heading line as the width needs", {
  skip_latex_tests()
  d <- data.frame(Study = "Study one", Analyte = c("Parent", "Parent", "Metabolite"), Value = 1:3)
  tables <- lapply(c("3cm", "9.5cm", "11.5cm"), function(width) {
    format(topic_table(d, topic_cols = c("Study", "Analyte"), topic_layout = "auto", widths = width), output = "latex")
  })
  out <- compile_latex(unlist(tables))
  expect_identical(grep("^(!|Overfull)", out$log, value = TRUE, useBytes = TRUE), character(0))
  levels <- grep("TltSetWidths {TLT", out$aux, fixed = TRUE, value = TRUE)
  expect_identical(sub(".*TLT[0-9][}][{][{]([0-9]).*", "\\1", levels), c("0", "1", "2"))
  text <- paste(out$pages, collapse = "\n")
  expect_identical(page_topics(text, "Study one(, [A-Z][a-z]+)?"), c(
    "Study one", "Study one", "Study one, Parent", "Study one, Metabolite"
  ))
})

test_that("a table is as wide as its heading lines, up to the line of text", {
  skip_latex_tests()
  x <- data.frame(Study = "Study ABC-123, multiple ascending dose", v = 1:2)
  tables <- lapply(list("header", "auto"), function(layout) {
    format(topic_table(x, topic_cols = "Study", topic_layout = layout, grid = TRUE, header_align = "center"), output = "latex")
  })
  out <- compile_latex(unlist(tables))
  expect_identical(grep("^(!|Overfull)", out$log, value = TRUE, useBytes = TRUE), character(0))
  expect_match(out$pages, "Study ABC-123, multiple ascending dose\\s+v?\\s*1", all = FALSE)
})
