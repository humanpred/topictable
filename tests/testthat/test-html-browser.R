browser_data <- data.frame(
  Study = rep(c("Study 101", "Study 102"), c(6, 5)),
  Treatment = rep(c("Placebo", "10 mg twice daily", "Placebo", "25 mg once daily"), c(3, 3, 2, 3)),
  Subject = 1:11,
  Population = rep(c("Pharmacokinetic", "Safety"), length.out = 11)
)
browser_topics <- c("Study", "Treatment")

# For each width of the space: the number of columns, of heading lines, of rows
# whose cells do not fill the columns, and by how much the table is too wide.
measure_script <- "
const shown = e => getComputedStyle(e).display != 'none';
const box = document.getElementById('box'), table = box.querySelector('table');
return [%s].map(width => {
  box.style.width = width + 'px';
  const cols = [...table.tHead.rows[0].cells].filter(shown).length;
  let bad = 0;
  for (const body of table.tBodies) {
    let open = [];
    for (const row of [...body.rows].filter(shown)) {
      const cells = [...row.cells].filter(shown);
      if (open.length + cells.reduce((n, c) => n + c.colSpan, 0) != cols) bad++;
      open = open.concat(cells.map(c => c.rowSpan)).map(n => n - 1).filter(n => n > 0);
    }
    bad += open.length;
  }
  const over = Math.max(0, Math.round(table.getBoundingClientRect().width - width));
  return [cols, [...table.querySelectorAll('.topictable-heading')].filter(shown).length, bad, over].join(',');
}).join(' ');"

test_that("topics move to the heading line one by one as the space gets narrower", {
  skip_browser_tests()
  tbl <- topic_table(browser_data, topic_cols = browser_topics, topic_layout = "auto")
  widths <- seq(700, 120, by = -10)
  body <- c("<div id=\"box\">", format(tbl, output = "html"), "</div>")
  # Bootstrap hides `hidden` elements with an `!important` rule.
  out <- run_chrome(
    body, sprintf(measure_script, paste(widths, collapse = ",")),
    css = "[hidden] { display: none !important; }"
  )
  values <- do.call(rbind, lapply(strsplit(strsplit(out, " ")[[1L]], ","), as.numeric))
  expect_identical(rle(values[, 1L])$values, c(4, 3, 2))
  expect_identical(unique(values[, 1:2]), rbind(c(4, 0), c(3, 2), c(2, 4)))
  expect_identical(unique(values[, 3L]), 0)
  # A table is only too wide with every topic in the heading line.
  expect_identical(unique(values[values[, 4L] > 0, 1L]), 2)
})

test_that("a topic value stays in view, also inside of Quarto's scrolling output", {
  skip_browser_tests()
  x <- data.frame(g = "A", v = 1:100)
  body <- c("<div class=\"cell-output-display\">", format(topic_table(x, topic_cols = "g"), output = "html"), "</div>")
  script <- "scrollTo(0, 500); return Math.round(document.querySelector('.topictable-value').getBoundingClientRect().top);"
  expect_identical(run_chrome(body, script, css = ".cell-output-display { overflow-x: auto; }"), "3")
})

test_that("a table shows in a parent that is as wide as its content", {
  skip_browser_tests()
  tbl <- format(topic_table(browser_data, topic_cols = browser_topics, topic_layout = "auto"), output = "html")
  body <- unlist(lapply(
    c("<div style='display: inline-block'>", "<table><tr><td>", "<div style='display: flex'>"),
    function(open) c(open, tbl, if (grepl("table", open)) "</td></tr></table>" else "</div>")
  ))
  script <- "return [...document.querySelectorAll('.topictable')].map(e => e.clientWidth >= e.scrollWidth && e.clientWidth > 200).join(',');"
  expect_identical(run_chrome(body, script), "true,true,true")
})

test_that("a table that is too wide scrolls in its own box", {
  skip_browser_tests()
  word <- "abcdefgh"
  x <- data.frame(a = word, b = word, c = word, d = word)
  tables <- list(
    topic_table(x, gutter_column = "30pt"),
    topic_table(x, header_inset = list(x = "2cm")),
    topic_table(data.frame(a = strrep("i", 30), b = word), font_face = "monospace"),
    topic_table(x, font_bold = TRUE, grid = TRUE),
    topic_table(data.frame(g = strrep("Pneumono", 7), v = 1), topic_cols = "g", topic_layout = "header"),
    topic_table(data.frame(g = strrep("Pneumono", 7), v = 1), topic_cols = "g", topic_layout = "auto")
  )
  script <- "
  const box = document.getElementById('box');
  for (let width = 900; width > 100; width -= 5) {
    box.style.width = width + 'px';
    if (document.documentElement.scrollWidth > 1000) return 'page';
    const table = box.querySelector('table'), inner = box.querySelector('.topictable');
    if (table.getBoundingClientRect().width > width + 0.5 && getComputedStyle(inner).overflowX != 'auto') return 'spills at ' + width;
  }
  return 'ok';"
  for (tbl in tables) {
    expect_identical(run_chrome(c("<div id=\"box\">", format(tbl, output = "html"), "</div>"), script), "ok")
  }
})

test_that("printed groups stay together under a repeated column header", {
  skip_browser_tests()
  x <- data.frame(g = rep(c("Group A", "Group B"), c(20, 20)), h = rep(c("a1", "a2", "b1"), c(8, 12, 20)), v = sprintf("row %02d", 1:40))
  printed <- function(height) {
    run_chrome(
      format(topic_table(x, topic_cols = c("g", "h")), output = "html"),
      css = sprintf("@page { size: 100mm %dmm; margin: 10mm } body { line-height: 20px }", height)
    )
  }
  first_rows <- function(pages) vapply(pages, function(page) regmatches(page, regexpr("row [0-9]+", page)), "", USE.NAMES = FALSE)
  pages <- printed(180)
  expect_identical(first_rows(pages), c("row 01", "row 21"))
  expect_match(pages, "^\\s*g\\s+h\\s+v\\s")
  expect_match(pages[[2L]], "Group B\\s+b1\\s+row 21")
  # A group that is longer than a page breaks between its inner groups.
  expect_identical(first_rows(printed(150))[1:3], c("row 01", "row 09", "row 21"))
})
