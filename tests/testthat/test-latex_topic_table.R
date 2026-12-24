latex_data <- data.frame(
  Site = c("A", "A", "A", "B"),
  Subject = c("S1", "S1", "S2", "S1"),
  Value = c(-1.5, 2, NA, 4),
  Note = c("50%", "[x]", "", "a&b"),
  stringsAsFactors = FALSE
)

latex_lines <- function(..., x = latex_data) {
  format(topic_table(x, ...), output = "latex")
}

expect_latex_refuses <- function(pattern, ...) {
  expect_error(latex_lines(...), pattern, class = "topictable_error_latex", fixed = TRUE)
}

test_that("a table with topic columns has this source", {
  expect_identical(
    latex_lines(topic_cols = c("Site", "Subject")),
    c(
      "\\begingroup",
      paste0(
        "\\TopicSetup{continued={(continued)},vertical=top,width=natural,rules=none,rule-space=false,",
        "keep-groups=true,keep-groups-min-fill=0.5,headings=0}"
      ),
      "\\begin{topiclongtable*}",
      "\\begin{longtable}{FlTlTrTl}",
      "\\hline",
      "{\\bfseries Site} & {\\bfseries Subject} & {\\bfseries Value} & {\\bfseries Note} \\\\",
      "\\hline",
      "\\endhead",
      "\\hline",
      "\\endlastfoot",
      "\\TopicGroupBreak{3}{1}\\TopicGroupBreak{2}{0}\\TopicLine \\Topic[A] & \\Topic[S1] & $-$1.5 & 50\\% \\\\",
      "\\TopicLine \\Topic & \\Topic & 2 & {[}x{]} \\\\",
      "\\TopicGroupBreak{1}{0}\\TopicLine \\Topic & \\Topic[S2] &  &  \\\\",
      "\\TopicGroupBreak{1}{1}\\TopicGroupBreak{1}{0}\\TopicLine \\Topic[B] & \\Topic[S1] & 4 & a\\&b \\\\",
      "\\end{longtable}",
      "\\end{topiclongtable*}",
      "\\endgroup"
    )
  )
})

test_that("a plain table has no topic commands, and an empty one has no rows", {
  out <- latex_lines(x = latex_data["Value"])
  expect_identical(grep("\\Topic[^S]", out, value = TRUE), character(0))
  expect_true("4 \\\\[0pt]" %in% out)
  empty <- latex_lines(x = latex_data[0L, ], topic_cols = "Site")
  expect_identical(empty[match("\\endlastfoot", empty) + 1L], "\\end{longtable}")
})

test_that("format(), as.character() and print() take `output`", {
  tbl <- topic_table(latex_data)
  expect_identical(as.character(tbl, output = "latex"), paste(format(tbl, output = "latex"), collapse = "\n"))
  expect_output(print(tbl, output = "latex"), "\\begin{longtable}", fixed = TRUE)
  expect_identical(format(tbl, output = "typst"), format(tbl))
  for (bad in list("word", NA_character_, character(0), NULL, 1)) {
    expect_error(format(tbl, output = bad), class = "topictable_error_output")
  }
})

test_that("two groups in a row that read the same stay two groups", {
  d <- data.frame(g = c(NA, "", "", NA), v = 1:4, stringsAsFactors = FALSE)
  d <- d[1:3, ]
  out <- latex_lines(x = d, topic_cols = "g")
  expect_identical(
    sub(".*TopicLine ", "", grep("TopicLine", out, value = TRUE)),
    c("\\Topic[] & 1 \\\\", "\\Topic[\\relax] & 2 \\\\", "\\Topic & 3 \\\\")
  )
})

test_that("options become LaTeX settings", {
  out <- latex_lines(
    topic_cols = "Site", topic_continued = NA, topic_rule = TRUE, topic_keep_groups = FALSE,
    topic_column_align_vertical = "middle", inset_x = 3, font_size = "10pt", na_text = "n/a", minus_sign = FALSE
  )
  expect_true(paste0(
    "\\TopicSetup{continued={},vertical=middle,width=natural,rules=topic,rule-space=false,",
    "keep-groups=false,keep-groups-min-fill=0.5,headings=0}"
  ) %in% out)
  expect_true("\\setlength{\\tabcolsep}{3bp}" %in% out)
  expect_true("\\fontsize{10bp}{12bp}\\selectfont" %in% out)
  expect_true(any(grepl("& n/a &", out, fixed = TRUE)))
  expect_true(any(grepl("& -1.5 &", out, fixed = TRUE)))
})

test_that("rules take their width and color", {
  out <- latex_lines(topic_cols = "Site", rule = topictable_options_rule(width = 1, color = "#ff0000"), header_cols = 1)
  rule <- "\\multispan{4}{\\color[HTML]{FF0000}\\leaders\\hrule height 1bp\\hfill}\\cr"
  expect_identical(sum(out == rule), 3L)
  expect_true("\\begin{longtable}{FlTl!{\\color[HTML]{FF0000}\\vrule width 1bp}TrTl}" %in% out)
  topic <- latex_lines(topic_cols = "Site", topic_rule = list(show = TRUE, width = 2, color = "#0000ff"))
  expect_true("\\setlength{\\arrayrulewidth}{2bp}" %in% topic)
  expect_true("\\arrayrulecolor[HTML]{0000FF}" %in% topic)
  expect_identical(topic[match("\\begin{topiclongtable*}", topic) + 1L], "\\arrayrulecolor[HTML]{0000FF}")
  text <- latex_lines(font_color = "#0000ff")
  expect_identical(sum(text == "\\multispan{4}{\\color[HTML]{000000}\\leaders\\hrule height 0.4pt\\hfill}\\cr"), 3L)
  expect_identical(sum(topic == "\\multispan{4}{\\leaders\\hrule height 0.4pt\\hfill}\\cr"), 3L)
})

test_that("a grid draws every rule", {
  out <- latex_lines(topic_cols = "Site", grid = TRUE, frame = list(top = FALSE), header_repeating = FALSE)
  expect_true("\\begin{longtable}{|Fl|Tl|Tr|Tl|}" %in% out)
  expect_match(out[[2L]], "rules=all", fixed = TRUE)
  expect_identical(sum(out == "\\hline"), 4L)
  expect_identical(out[match("\\endfirsthead", out) + 1L], "\\endhead")
  expect_true("\\endfoot" %in% out)
})

test_that("fills and header alignment are set per cell", {
  out <- latex_lines(
    topic_cols = "Site", fill = list(color = "#eeeeee", stripe = "#cccccc"), header_fill = "#aaaaaa",
    header_align = "center", header_cols = 1, header_column_fill = "#bbbbbb"
  )
  expect_true(any(startsWith(out, "\\multicolumn{1}{c}{\\cellcolor[HTML]{AAAAAA}{\\bfseries Site}} & \\multicolumn{1}{c|}")))
  expect_match(out[[2L]], "rules=none,rule-space=true", fixed = TRUE)
  rows <- grep("TopicLine", out, value = TRUE)
  expect_match(rows[[2L]], paste0(
    "\\cellcolor[HTML]{EEEEEE}\\Topic & \\cellcolor[HTML]{BBBBBB}S1 & \\cellcolor[HTML]{CCCCCC}2"
  ), fixed = TRUE)
})

test_that("widths become paragraph columns", {
  spec <- function(...) grep("begin{longtable}", latex_lines(...), fixed = TRUE, value = TRUE)
  expect_identical(
    spec(x = latex_data[3:4], widths = c("3cm", "auto")),
    "\\begin{longtable}{F>{\\raggedleft\\arraybackslash}p{\\dimexpr 3cm-2\\tabcolsep\\relax}Tl}"
  )
  expect_match(spec(x = latex_data["Note"], widths = "40%", align_vertical = "bottom"), "b{\\dimexpr 0.4\\linewidth", fixed = TRUE)
  shares <- spec(x = latex_data[2:4], widths = c("1fr", "30pt", "3fr"))
  expect_match(shares, "{\\dimexpr 0.25\\dimexpr\\linewidth-30bp\\relax-2\\tabcolsep\\relax}", fixed = TRUE)
  expect_match(shares, "{\\dimexpr 0.75\\dimexpr\\linewidth-30bp\\relax-2\\tabcolsep\\relax}", fixed = TRUE)
})

test_that("fractions leave room for vertical rules", {
  grid <- latex_lines(x = latex_data[3:4], widths = c("1fr", "1fr"), grid = list(show = TRUE, width = 2))
  expect_match(grid, "0.5\\dimexpr\\linewidth-2bp-2bp-2bp\\relax", fixed = TRUE, all = FALSE)
  header <- latex_lines(x = latex_data[3:4], widths = c("1fr", "1fr"), header_cols = 1)
  expect_match(header, "0.5\\dimexpr\\linewidth-0.4pt\\relax", fixed = TRUE, all = FALSE)
})

test_that("options without effect in LaTeX output are not refused", {
  expect_identical(
    latex_lines(topic_cols = "Site", topic_heading_fill = "#ff000080", header_column_rule = list(style = "dashed")),
    latex_lines(topic_cols = "Site")
  )
  expect_latex_refuses("header$column$rule$style", header_cols = 1, header_column_rule = list(style = "dashed"))
})

test_that("a fraction needs a width for every column", {
  expect_error(latex_lines(topic_cols = "Site", widths = c("1fr", "1fr", "1fr")), class = "topictable_error_widths")
  expect_error(latex_lines(x = latex_data[3:4], widths = c("1fr", "auto")), class = "topictable_error_latex")
  expect_error(latex_lines(x = latex_data[3:4], widths = c("0fr", "0fr")), class = "topictable_error_latex")
})

test_that("options LaTeX output cannot follow are refused", {
  expect_latex_refuses("topic$heading$font$face", topic_cols = "Site", topic_layout = "header", topic_heading_font_face = "Arial")
  expect_latex_refuses("transparency", topic_cols = "Site", topic_layout = "auto", topic_heading_fill = "#ff000080")
  expect_latex_refuses("header$font$face", header_font_face = "Arial")
  expect_latex_refuses("grid$style", grid = list(show = TRUE, style = "dashed"))
  expect_latex_refuses("frame$top$style", rule_style = "dotted")
  expect_latex_refuses("inset", inset = 3)
  expect_latex_refuses("header$inset", header_inset = 3)
  expect_latex_refuses("gutter", gutter_row = 3)
  expect_latex_refuses("header$align$vertical", header_align_vertical = "middle")
  expect_latex_refuses("topic$rule with grid", topic_cols = "Site", topic_rule = TRUE, grid = TRUE)
  expect_latex_refuses("transparency", fill = "#ff000080")
  expect_latex_refuses("a fill behind", topic_cols = "Site", fill = "#ff0000", topic_column_align_vertical = "middle")
})

test_that("a hidden rule may have any style", {
  expect_identical(latex_lines(topic_rule = list(show = FALSE, style = "dashed")), latex_lines())
})

test_that("a knitted LaTeX document gets LaTeX and the package", {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  tbl <- topic_table(latex_data)
  knitr::opts_knit$set(rmarkdown.pandoc.to = "latex")
  out <- knitr::knit_print(tbl)
  expect_identical(as.character(out), paste(c("```{=latex}", format(tbl, output = "latex"), "```"), collapse = "\n"))
  expect_identical(attr(out, "knit_meta"), .latex_dependencies())
  knitr::opts_knit$set(rmarkdown.pandoc.to = "typst")
  out <- knitr::knit_print(tbl)
  expect_match(as.character(out), "^```\\{=typst\\}")
  expect_null(attr(out, "knit_meta"))
})

test_that("an Rnw document gets the LaTeX source without a fence", {
  dir <- tempfile("rnw")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  input <- file.path(dir, "r.Rnw")
  writeLines(c(
    "\\documentclass{article}", "\\begin{document}", "<<echo=FALSE>>=",
    "topictable::topic_table(data.frame(x = 1))", "@", "\\end{document}"
  ), input)
  out <- file.path(dir, "r.tex")
  knitr::knit(input, output = out, quiet = TRUE, envir = new.env())
  lines <- readLines(out)
  expect_false(any(grepl("```", lines, fixed = TRUE)))
  expect_true("\\begin{longtable}{Fr}" %in% lines)
})

test_that("outer topics can be in the heading line", {
  body <- function(out) out[seq(match("\\endlastfoot", out) + 1L, match("\\end{longtable}", out) - 1L)]
  mixed <- latex_lines(topic_cols = c("Site", "Subject"), topic_layout = c("header", "column"), topic_labels = TRUE)
  expect_match(mixed[[2L]], paste0(
    ",headings=1,heading-style={\\bfseries},heading-separator={, },heading-align=left,heading-fill={},",
    "heading-continued={(continued)},heading-repeat=true,heading-vertical-rules=false}"
  ), fixed = TRUE)
  expect_true("\\begin{longtable}{FlTrTl}" %in% mixed)
  expect_true("{\\bfseries Subject} & {\\bfseries Value} & {\\bfseries Note} \\\\" %in% mixed)
  expect_identical(body(mixed), c(
    "\\TopicHeading{1}{{Site: A}}\\TopicGroupBreak{3}{1}\\TopicGroupBreak{2}{0}\\TopicLine \\Topic[S1] & $-$1.5 & 50\\% \\\\",
    "\\TopicLine \\Topic & 2 & {[}x{]} \\\\",
    "\\TopicGroupBreak{1}{0}\\TopicLine \\Topic[S2] &  &  \\\\",
    "\\TopicHeading{1}{{Site: B}}\\TopicGroupBreak{1}{1}\\TopicGroupBreak{1}{0}\\TopicLine \\Topic[S1] & 4 & a\\&b \\\\"
  ))
  all <- latex_lines(topic_cols = c("Site", "Subject"), topic_layout = "header")
  expect_match(all[[2L]], ",headings=2,", fixed = TRUE)
  expect_true("\\begin{longtable}{FrTl}" %in% all)
  expect_identical(sub("\\\\TopicGroup.*", "", body(all)), c(
    "\\TopicHeading{1}{{A}{S1}}", "\\TopicLine 2 & {[}x{]} \\\\", "\\TopicHeading{2}{{A}{S2}}",
    "\\TopicHeading{1}{{B}{S1}}"
  ))
})

test_that("heading options become LaTeX settings, and empty topics have a text", {
  out <- latex_lines(
    x = data.frame(g = c(NA, "", "a%"), v = 1:3), topic_cols = "g", topic_layout = "header", topic_continued = NA,
    grid = TRUE, topic_heading = list(repeating = FALSE, sep = " | ", fill = "#eeeeee", align = "center", font = list(italic = TRUE))
  )
  expect_match(out[[2L]], "rule-space=true", fixed = TRUE)
  expect_match(out[[2L]], paste0(
    "heading-style={\\bfseries\\itshape},heading-separator={ \\textbar{} },heading-align=center,heading-fill={[HTML]{EEEEEE}},",
    "heading-continued={},heading-repeat=false,heading-vertical-rules=true}"
  ), fixed = TRUE)
  expect_identical(
    sub(".*Heading[{]1[}][{][{](.*)[}][}].TopicG.*", "\\1", grep("TopicHeading{", out, fixed = TRUE, value = TRUE)),
    c("(missing)", "(blank)", "a\\%")
  )
  filled <- latex_lines(topic_cols = "Site", topic_layout = "header", fill = "#ffdd88")
  expect_match(filled[[2L]], "heading-fill={[HTML]{FFDD88}}", fixed = TRUE)
  # A fill behind topic values matters only where a topic is a column.
  expect_silent(latex_lines(topic_cols = "Site", topic_layout = "header", fill = "#ff0000", align_vertical = "middle"))
})

test_that("\"auto\" leaves the topic columns to LaTeX", {
  out <- latex_lines(topic_cols = c("Site", "Subject"), topic_layout = "auto", rule_width = 1, grid = TRUE)
  expect_match(out[[3L]], ",headings=auto,", fixed = TRUE)
  bar <- "!{\\vrule width 1bp}"
  expect_true(sprintf("\\begin{longtable}{%s*{\\TopicColumn{1}}{Tl%s}*{\\TopicColumn{2}}{Tl%s}Tr%sTl%s}", bar, bar, bar, bar, bar) %in% out)
  expect_true("\\multispan{\\numexpr2+\\TopicColumn{1}+\\TopicColumn{2}\\relax}{\\leaders\\hrule height 1bp\\hfill}\\cr" %in% out)
  expect_true("\\TopicHeaderCells{{{\\bfseries Site}}{{\\bfseries Subject}}} {\\bfseries Value} & {\\bfseries Note} \\\\" %in% out)
  expect_true("\\TopicLine \\TopicCells{{\\Topic}{\\Topic}} 2 & {[}x{]} \\\\" %in% out)
})

test_that("the rule at the left stays when the first columns leave", {
  out <- latex_lines(topic_cols = c("Site", "Subject"), topic_layout = "auto", grid = TRUE, header_align = "center")
  expect_true(paste0(
    "\\TopicHeaderCells{{\\multicolumn{1}{|c|}{{\\bfseries Site}}}",
    "{\\multicolumn{1}{*{\\numexpr1-\\TopicColumn{1}\\relax}{|}c|}{{\\bfseries Subject}}}} ",
    "\\multicolumn{1}{*{\\numexpr1-\\TopicColumn{2}\\relax}{|}c|}{{\\bfseries Value}} & ",
    "\\multicolumn{1}{c|}{{\\bfseries Note}} \\\\"
  ) %in% out)
})

test_that("\"auto\" keeps a column in a table of topic columns, and empty tables", {
  both <- latex_lines(x = latex_data[1:2], topic_cols = c("Site", "Subject"), topic_layout = "auto")
  expect_true("\\begin{longtable}{*{\\TopicColumn{1}}{Tl}Tl}" %in% both)
  expect_match(both, "\\TopicHeading{1}{{B}}", fixed = TRUE, all = FALSE)
  expect_match(both, "\\TopicCells{{\\Topic[B]}} \\Topic[S1] \\\\", fixed = TRUE, all = FALSE)
  one <- latex_data["Site"]
  expect_identical(
    latex_lines(x = one, topic_cols = "Site", topic_layout = "auto"), latex_lines(x = one, topic_cols = "Site")
  )
  expect_identical(
    latex_lines(x = latex_data[0L, ], topic_cols = "Site", topic_layout = "auto"),
    latex_lines(x = latex_data[0L, ], topic_cols = "Site")
  )
})
