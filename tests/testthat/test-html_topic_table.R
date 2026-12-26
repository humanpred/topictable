html_data <- data.frame(
  Site = c("A", "A", "A", "B"),
  Subject = c("1", "1", "2", "2"),
  Value = c(-1.5, 2, NA, 4),
  Note = c("x<y", "b", "c", "d")
)

# The lines of a table without its `<style>`.
html_lines <- function(..., x = html_data) {
  out <- format(topic_table(x, ...), output = "html")
  out[-seq_len(which(out == "</style>"))]
}

# The text of the `<style>` that a table has of its own.
html_own_css <- function(...) {
  out <- format(topic_table(html_data, ...), output = "html")
  setdiff(out[seq_len(which(out == "</style>"))], c("<style>", "</style>", .html_css()))
}

table_tag <- function(style) {
  sprintf("<table data-quarto-disable-processing=\"true\" data-quarto-bootstrap=\"false\" style=\"%s\">", style)
}
frame_style <- paste(
  sprintf("--topictable-%s: 1px solid currentcolor", c("top", "header", "bottom")),
  collapse = "; "
)

test_that("a table without topics is an HTML table with escaped cells", {
  out <- html_lines(x = html_data[1:2, 3:4])
  expect_match(out[[1L]], "^<div class=\"topictable-space\" style=\"contain-intrinsic-inline-size: [0-9.]+em\">$")
  expect_identical(out[-(1:2)], c(
    table_tag(frame_style),
    paste0(
      "<thead style=\"font-weight: bold\"><tr><th scope=\"col\" class=\"topictable-right\">Value</th>",
      "<th scope=\"col\">Note</th></tr></thead>"
    ),
    paste0("<tbody><tr class=\"topictable-start\"><td class=\"topictable-right\">&minus;1.5</td><td>x&lt;y</td></tr>"),
    paste0("<tr class=\"topictable-start\"><td class=\"topictable-right\">2</td><td>b</td></tr></tbody>"),
    "</table>", "</div>", "</div>"
  ))
  expect_match(out[[2L]], "^<div class=\"topictable topictable-below-[0-9_]+-0\">$")
})

test_that("a topic value is one cell over the rows of its group", {
  out <- html_lines(topic_cols = c("Site", "Subject"))
  expect_identical(out[5:8], c(
    paste0(
      "<tbody><tr class=\"topictable-start\">",
      "<th scope=\"row\" rowspan=\"3\" class=\"topictable-topic-1\"><div class=\"topictable-value\">A</div></th>",
      "<th scope=\"row\" rowspan=\"2\" class=\"topictable-topic-2\"><div class=\"topictable-value\">1</div></th>",
      "<td class=\"topictable-right\">&minus;1.5</td><td>x&lt;y</td></tr>"
    ),
    "<tr><td class=\"topictable-right\">2</td><td>b</td></tr>",
    paste0(
      "<tr class=\"topictable-start topictable-group\">",
      "<th scope=\"row\" class=\"topictable-topic-2\"><div class=\"topictable-value\">2</div></th>",
      "<td class=\"topictable-right\"></td><td>c</td></tr></tbody>"
    ),
    paste0(
      "<tbody><tr class=\"topictable-start topictable-group\">",
      "<th scope=\"row\" class=\"topictable-topic-1 topictable-end\"><div class=\"topictable-value\">B</div></th>",
      "<th scope=\"row\" class=\"topictable-topic-2 topictable-end\"><div class=\"topictable-value\">2</div></th>",
      "<td class=\"topictable-right\">4</td><td>d</td></tr></tbody>"
    )
  ))
})

test_that("topics in the heading line are rows over all columns", {
  out <- html_lines(topic_cols = c("Site", "Subject"), topic_layout = "header", topic_labels = TRUE)
  expect_match(out[[4L]], "^<thead [^>]*><tr><th scope=\"col\" class=\"topictable-right\">Value</th>")
  heads <- unlist(regmatches(out, gregexpr("<tr class=\"topictable-heading.*?</tr>", out, perl = TRUE)))
  expect_identical(heads, sprintf(
    "<tr class=\"topictable-heading topictable-start%s\" style=\"font-weight: bold\"><th colspan=\"2\">%s</th></tr>",
    c("", " topictable-group", " topictable-group"),
    c("Site: A, Subject: 1", "Site: A, Subject: 2", "Site: B, Subject: 2")
  ))
  # Only the heading lines have the rule of a group, not the rows under them.
  expect_identical(lengths(regmatches(out, gregexpr("topictable-group", out))), c(0L, 0L, 0L, 0L, 0L, 0L, 1L, 1L, 0L, 0L, 0L))
  mixed <- html_lines(topic_cols = c("Site", "Subject"), topic_layout = c("header", "column"))
  expect_identical(sum(grepl("<th colspan=\"3\">", mixed)), 2L)
  expect_identical(sum(grepl("topictable-topic-2", mixed)), 4L)
  expect_false(any(grepl("topictable-topic-1", mixed)))
})

test_that("\"auto\" holds each form and hides the headings where there is no CSS", {
  tbl <- topic_table(html_data, topic_cols = c("Site", "Subject"), topic_layout = "auto")
  out <- html_lines(topic_cols = c("Site", "Subject"), topic_layout = "auto")
  count <- function(pattern) sum(lengths(regmatches(out, gregexpr(pattern, out))))
  expect_identical(count("topictable-heading-1\\b[^>]* hidden><th colspan=\"3\">"), 2L)
  expect_identical(count("topictable-heading-2\\b[^>]* hidden><th colspan=\"2\">"), 3L)
  expect_identical(count("<tr class=\"topictable-heading"), 5L)
  # The rule of a group moves to its heading line, so rows know their level.
  expect_identical(count("topictable-level-1"), 1L)
  expect_identical(count("topictable-level-2"), 1L)
  css <- html_own_css(topic_cols = c("Site", "Subject"), topic_layout = "auto")
  space <- grep("^@container", css, value = TRUE)
  widths <- as.numeric(regmatches(space, regexpr("[0-9.]+(?=em\\) \\{)", space, perl = TRUE)))
  expect_length(widths, 3L)
  expect_true(all(diff(widths) < 0))
  # Exactly one form for each width: the ranges meet and do not overlap.
  expect_identical(space[[1L]], sprintf("@container (%sem <= width < %sem) {", widths[[2L]], widths[[1L]]))
  expect_identical(space[[2L]], sprintf("@container (width < %sem) {", widths[[2L]]))
  expect_match(space[[3L]], "overflow-x: auto", fixed = TRUE)
  # Without CSS, as on a Markdown page, only the columns are written.
  plain <- .html_table(tbl, css = FALSE)
  expect_false(any(grepl("<style>|topictable-heading|topictable-below", plain)))
  expect_identical(sum(grepl("rowspan=\"3\"", plain)), 1L)
})

test_that("a table whose every column is a topic keeps the innermost as a column", {
  x <- unique(html_data[c("Site", "Subject")])
  out <- html_lines(x = x, topic_cols = c("Site", "Subject"), topic_layout = "auto")
  expect_true(any(grepl("topictable-heading-1", out)))
  expect_false(any(grepl("topictable-heading-2", out)))
})

test_that("a table without rows has its column header", {
  for (layout in c("column", "auto")) {
    out <- html_lines(x = html_data[0, ], topic_cols = "Site", topic_layout = layout)
    expect_identical(sum(grepl("<tbody>", out)), 0L)
    expect_identical(lengths(regmatches(out[[4L]], gregexpr("<th scope", out[[4L]]))), 4L)
  }
})

test_that("missing values, raw columns and minus signs follow their options", {
  out <- html_lines(na_text = "<none>", raw_cols = "Note", minus_sign = FALSE)
  expect_match(out[[5L]], "<td class=\"topictable-right\">-1.5</td><td>x<y</td>", fixed = TRUE)
  expect_match(out[[7L]], "<td class=\"topictable-right\">&lt;none&gt;</td>", fixed = TRUE)
  x <- data.frame(g = c(NA, ""), v = 1:2)
  heads <- html_lines(x = x, topic_cols = "g", topic_layout = "header")
  expect_match(heads[[5L]], "<th colspan=\"1\">(missing)</th>", fixed = TRUE)
  expect_match(heads[[6L]], "<th colspan=\"1\">(blank)</th>", fixed = TRUE)
})

test_that("rules, fills, alignment and padding are written on the table", {
  tag <- function(...) html_lines(topic_cols = "Site", ...)[[3L]]
  expect_identical(tag(frame = list(top = FALSE, bottom = FALSE), header_rule = FALSE), sub(" style=\"\"", "", table_tag("")))
  expect_match(tag(topic_rule = TRUE), "--topictable-group: 0.5pt solid currentcolor", fixed = TRUE)
  expect_match(
    tag(grid = list(show = TRUE, style = "dotted"), rule_color = "#ff000080", rule_width = "2pt"),
    "--topictable-grid: 2pt dotted #ff000080", fixed = TRUE
  )
  expect_match(
    tag(header_cols = 1L, header_column_rule = list(show = TRUE, color = "red")),
    "--topictable-side: 1px solid #ff0000", fixed = TRUE
  )
  expect_match(tag(fill = "#ffdd88", align_vertical = "middle"), "--topictable-fill: #ffdd88; --topictable-vertical: middle", fixed = TRUE)
  expect_match(tag(inset_x = "3pt", inset_top = "1pt"), "--topictable-padding: 1pt 3pt 0.2em 3pt\"", fixed = TRUE)
  expect_match(
    tag(gutter_column = "4pt"),
    "style=\"border-collapse: separate; border-bottom: 0; border-spacing: 4pt 0;", fixed = TRUE
  )
})

test_that("options of a part of the table are written on that part", {
  out <- html_lines(
    topic_cols = "Site", fill_stripe = "#eeeeee", header_cols = 1L,
    font = list(face = c("Tom's", "serif"), size = "9pt"),
    header = list(font = list(color = "white", italic = TRUE), fill = "#333333", inset = list(y = "4pt"), repeating = FALSE),
    header_column_font_bold = TRUE, topic_column = list(align = list(horizontal = "right", vertical = "bottom"))
  )
  expect_match(
    out[[1L]], "<div class=\"topictable-space\" style=\"font-family: &#39;Tom\\&#39;s&#39;, serif; font-size: 9pt; contain-",
    fixed = TRUE
  )
  expect_match(out[[4L]], paste0(
    "<thead style=\"color: #ffffff; font-weight: bold; font-style: italic; display: table-row-group; ",
    "--topictable-fill: #333333; --topictable-padding: 4pt 0.5em 4pt 0.5em\">"
  ), fixed = TRUE)
  # The stripe is not behind a topic value, which can span rows with and without.
  expect_match(out[[5L]], paste0(
    "class=\"topictable-topic-1 topictable-right\" ",
    "style=\"--topictable-fill: none; --topictable-vertical: bottom\""
  ), fixed = TRUE)
  expect_identical(out[[6L]], paste0(
    "<tr style=\"--topictable-fill: #eeeeee\"><th scope=\"row\" class=\"topictable-side\" style=\"font-weight: bold\">1</th>",
    "<td class=\"topictable-right\">2</td><td>b</td></tr>"
  ))
  heads <- html_lines(topic_cols = "Site", topic_layout = "header", topic_heading = list(fill = "red", align = list(horizontal = "center")))
  expect_match(heads[[5L]], "style=\"font-weight: bold; --topictable-fill: #ff0000\"><th colspan=\"3\" class=\"topictable-center\">A</th>", fixed = TRUE)
  expect_match(html_lines(header_align_horizontal = "center")[[4L]], "<th scope=\"col\" class=\"topictable-center\">Site</th>", fixed = TRUE)
  expect_false(any(grepl("topictable-keep", html_lines(topic_cols = "Site", topic_keep_groups = FALSE))))
})

test_that("widths are those of the columns, and fractions share the line", {
  cols <- function(widths) html_lines(x = html_data[1:3], topic_cols = "Site", widths = widths)
  out <- cols(c("3cm", "auto"))
  expect_identical(out[[4L]], "<colgroup><col class=\"topictable-topic-1\"><col style=\"width: 3cm\"><col></colgroup>")
  expect_match(out[[5L]], "<th scope=\"col\" style=\"min-width: 3cm\">Subject</th>", fixed = TRUE)
  out <- cols(c("1fr", "3fr"))
  expect_match(out[[3L]], "style=\"width: 100%;", fixed = TRUE)
  expect_match(out[[4L]], "<col style=\"width: 25%\"><col style=\"width: 75%\">", fixed = TRUE)
  expect_match(cols(c("40%", "2fr"))[[4L]], "<col style=\"width: 40%\"><col style=\"width: 60%\">", fixed = TRUE)
  expect_identical(cols(c("0fr", "0fr")), cols(NULL))
  expect_identical(cols(c("auto", "auto")), cols(NULL))
})

test_that("the width of a text is that of its longest part without a break", {
  expect_identical(.html_text_width(c("ab", "ab c", "ab-c", "", "12-34")), c(1.12, 1.12, 1.48, 0, 2.6))
  expect_identical(.html_text_width(c("AB", "MW", "ij", "\u4e2d\u6587x")), c(1.4, 1.8, 0.72, 1.56))
  expect_identical(.html_text_width(c("il", "\u4e2d"), mono = TRUE), c(1.24, 1.24))
  expect_identical(.html_text_width(character(0)), numeric(0))
})

test_that("a length counts for the least width of a table", {
  space <- function(...) sub(" .*", "", sub("@container (width < ", "", tail(html_own_css(...), 1L), fixed = TRUE))
  # Four columns with 1em of padding each; the header is bold.
  headers <- 1.1 * .html_text_width(names(html_data)) + 1
  expect_identical(space(), sprintf("%sem)", ceiling(sum(headers) * 10) / 10))
  wide <- html_own_css(widths = c("72pt", "auto", "auto", "auto"))
  expect_match(tail(wide, 1L), sprintf("(width < calc(%sem + 72pt))", ceiling((sum(headers[-1L]) + 1) * 10) / 10), fixed = TRUE)
  expect_match(tail(wide, 1L), "\\.topictable-below-[0-9_]+-72 \\{ overflow-x: auto; \\}")
})

test_that("the least width counts padding, gutters, bold text and heading lines", {
  size <- function(...) as.numeric(sub("em.*", "", sub("@container (width < ", "", tail(html_own_css(...), 1L), fixed = TRUE)))
  text <- .html_text_width(names(html_data))
  up <- function(x) ceiling(x * 10) / 10
  expect_identical(size(header_inset_x = "2em"), up(sum(1.1 * text + 4)))
  expect_identical(size(gutter_column = "2em"), up(sum(1.1 * text + 1) + 10))
  expect_identical(size(header_font_bold = FALSE), up(sum(text + 1)))
  expect_identical(size(header_font_bold = NA, font_bold = TRUE), up(sum(1.1 * text + 1)))
  expect_identical(size(font_face = "Courier New"), up(sum(1.1 * 0.62 * nchar(names(html_data)) + 1)))
  long <- list(topic_cols = "Site", topic_layout = "header", topic_labels = TRUE, topic_label_sep = strrep("n", 60))
  line <- .html_text_width(paste0("Site", strrep("n", 60), c("A", "B")))
  expect_identical(do.call(size, long), up(1.1 * max(line) + 1))
  # With "auto", a form that needs more than the one before it is of no use.
  long$topic_layout <- "auto"
  css <- do.call(html_own_css, long)
  widths <- as.numeric(regmatches(css, regexpr("(?<=width < )[0-9.]+", css, perl = TRUE)))
  expect_identical(widths[[1L]], widths[[2L]])
})

test_that("the options for repeating on a page change nothing", {
  base <- format(topic_table(html_data, topic_cols = "Site", topic_layout = "header"), output = "html")
  for (name in c("topic_continued", "topic_heading_repeating")) {
    value <- if (name == "topic_continued") "(more)" else FALSE
    args <- c(list(html_data, topic_cols = "Site", topic_layout = "header"), stats::setNames(list(value), name))
    expect_identical(format(do.call(topic_table, args), output = "html"), base)
  }
})

test_that("a knitted document gets the language of its format", {
  old <- knitr::opts_knit$get("rmarkdown.pandoc.to")
  on.exit(knitr::opts_knit$set(rmarkdown.pandoc.to = old))
  tbl <- topic_table(html_data, topic_cols = "Site")
  for (to in c("html", "html4", "html5", "revealjs", "epub", "epub3")) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = to)
    out <- knitr::knit_print(tbl)
    expect_identical(as.character(out), paste(c("```{=html}", format(tbl, output = "html"), "```"), collapse = "\n"))
    expect_null(attr(out, "knit_meta"))
  }
  for (to in c("gfm", "markdown_github", "gfm-yaml_metadata_block", "commonmark_x")) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = to)
    out <- as.character(knitr::knit_print(tbl))
    expect_identical(out, paste(c("```{=html}", .html_table(tbl, css = FALSE), "```"), collapse = "\n"))
  }
  for (to in c("docx", "pptx", "odt", "rst")) {
    knitr::opts_knit$set(rmarkdown.pandoc.to = to)
    expect_error(knitr::knit_print(tbl), to, class = "topictable_error_output")
  }
})
