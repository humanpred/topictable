# These tests compile a table's Typst source and read the PDF; see
# helper-quarto.R (`compile_typst_table()`, which fails a test on any
# compiler warning) and helper-typst-topics.R (`expect_topic_lines()` and
# `expect_topic_column_words()`, which hold the rules a page must follow).

# A page that holds the column header and seven one-line rows at 9pt.
seven_row_page <- "#set page(width: 14cm, height: 6.4cm, margin: 0.8cm)"

# A table of one-line rows, one topic column `Subject` whose groups have
# the given sizes.
subject_groups <- function(sizes) {
  n <- sum(sizes)
  data.frame(
    Subject = rep(sprintf("S%02d", seq_along(sizes)), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(n))
  )
}

# A topic value of four lines in a column about 2.5cm wide.
long_value <- function(k) {
  paste0("G", k, " lorem ipsum dolor sit amet consectetur adipiscing")
}

test_that("a topic value repeats on a page that starts on its group's last row, and not after a group that fills a page", {
  skip_typst_compile_tests()
  # Page 1 is filled by the first group (7 rows) exactly; the second group
  # (8 rows) is longer than a page and repeats on its last row at the top of
  # page 3; S05 (5), S06 (6) and S07 (2) each fit a page and move whole to
  # the next page.
  d <- subject_groups(c(7, 8, 1, 1, 5, 6, 2))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, "Subject", continued = "(continued)")
  expect_identical(rows_per_page, c(7L, 7L, 3L, 5L, 6L, 2L))
  # What that means on the pages, spelled out once: page 2 starts a group,
  # page 3 starts with a repeat of the 8-row group, and pages 4-6 each start
  # a group that moved whole.
  expect_identical(first_row_line(pages[[2]]), c("S02", "t1", "r008"))
  expect_identical(first_row_line(pages[[3]]), c("S02", "(continued)", "t8", "r015"))
  expect_identical(first_row_line(pages[[4]]), c("S05", "t1", "r018"))
  expect_identical(first_row_line(pages[[5]]), c("S06", "t1", "r023"))
  expect_identical(first_row_line(pages[[6]]), c("S07", "t1", "r029"))
})

test_that("a table whose every group is one row repeats nothing", {
  skip_typst_compile_tests()
  d <- subject_groups(rep(1, 16))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 2L))
  expect_false(any(unlist(lapply(pages, function(page) page$text)) == "(continued)"))
})

test_that("a repeated value has no mark when the table has none", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page, topic_continued = NA)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
})

test_that("missing and empty topic values are groups, and their repeat is as empty as they are", {
  skip_typst_compile_tests()
  d <- subject_groups(c(9, 9, 9))
  d$Subject <- rep(c("S01", "", NA), each = 9)
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 7L, 6L))
  # Page 2 starts in the group of S01. Page 3 starts in the empty group and
  # page 4 in the missing one: a mark stands on the last line of its value,
  # and these values have no line.
  expect_identical(first_row_line(pages[[2]]), c("S01", "(continued)", "t8", "r008"))
  expect_identical(first_row_line(pages[[3]]), c("t6", "r015"))
  expect_identical(first_row_line(pages[[4]]), c("t4", "r022"))
  # A column with no word in it at all.
  d$Subject <- rep(c(NA, ""), times = c(14, 13))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 7L, 6L))
  expect_false("(continued)" %in% word_places(pages)$text)
})

test_that("three nested topic columns each repeat on a new page, and restart under a new outer value", {
  skip_typst_compile_tests()
  d <- data.frame(
    Part = rep(c("P1", "P2"), times = c(17, 12)),
    Treatment = rep(c("10mg", "20mg", "10mg"), times = c(9, 8, 12)),
    Subject = rep(c("S01", "S02", "S01", "S01", "S02"), times = c(5, 4, 8, 6, 6)),
    time = sprintf("t%d", sequence(c(5, 4, 8, 6, 6))),
    id = sprintf("r%03d", 1:29)
  )
  pages <- compile_typst_table(d, c("Part", "Treatment", "Subject"), page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)")
  expect_identical(rows_per_page, c(5L, 7L, 5L, 6L, 6L))
  # Page 2: S02 (4 rows) moves whole while Part and Treatment continue.
  # Page 3: S01 of P1/20mg (8 rows > 7) breaks so all three continue.
  # Page 4: S01 of P2 (6 rows) moves whole and starts a new group although
  # its value matches the row above it, because its part is new.
  expect_identical(
    first_row_line(pages[[2]]),
    c("P1", "(continued)", "10mg", "(continued)", "S02", "t1", "r006")
  )
  expect_identical(
    first_row_line(pages[[3]]),
    c("P1", "(continued)", "20mg", "(continued)", "S01", "(continued)", "t4", "r013")
  )
  expect_identical(row_line(pages[[4]], "r018"), c("P2", "10mg", "S01", "t1", "r018"))
})

test_that("a topic value repeats at the top of each column of a two-column page", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10, 10))
  pages <- compile_typst_table(d, "Subject", page = "#set page(width: 20cm, height: 6.4cm, margin: 0.8cm, columns: 2)")
  # A word is in the right column when it starts right of the page's middle
  # (10cm is 283.5pt).
  rows_per_column <- expect_topic_lines(pages, d, "Subject", continued = "(continued)", column_breaks = 283.5)
  expect_identical(rows_per_column, c(7L, 7L, 7L, 7L, 2L))
  # The second column of page 1 starts with a repeat on the same page.
  page <- pages[[1]]
  repeat_word <- page[page$text == "(continued)", ]
  expect_identical(nrow(repeat_word), 1L)
  expect_gt(repeat_word$x, 283.5)
  expect_identical(repeat_word$y, min(page$y[page$text %in% d$id]))
})

test_that("a wrapped topic value taller than its group's rows is right, without a warning, at every page size", {
  skip_typst_compile_tests()
  # A value of four or five lines in groups of three one-line rows.
  d <- data.frame(T1 = rep(long_value(1:8), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  sizes <- rbind(
    # A size at which the first version of this layout did not converge
    # (a compiler warning, and a value printed twice on a page).
    data.frame(width = 7, height = 5.2),
    expand.grid(width = c(7, 8.5), height = seq(4.4, 8, by = 0.6))
  )
  page_counts <- integer(nrow(sizes))
  for (idx in seq_len(nrow(sizes))) {
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", sizes$width[[idx]], sizes$height[[idx]])
    pages <- compile_typst_table(d, "T1", page = page, widths = c(x = "1.2cm", id = "1.2cm"), topic_continued = NA)
    # Text may reach the bottom margin, 0.8cm (22.7pt) above the page's end.
    expect_topic_column_words(pages, d, "T1", continued = "", bottom = sizes$height[[idx]] / 2.54 * 72 - 22.6)
    page_counts[[idx]] <- length(pages)
  }
  # From one group on a page (8 pages) to three groups on a page (3 pages).
  expect_identical(range(page_counts), c(3L, 8L))
})

test_that("what a topic cell shows does not change the layout", {
  skip_typst_compile_tests()
  d <- data.frame(T1 = rep(long_value(1:8), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  src <- typst_table_document(d, "T1", page = "#set page(width: 7cm, height: 6.2cm, margin: 0.8cm)", widths = c(x = "1.2cm", id = "1.2cm"))
  # Where every row is: with the repeat decided by the layout, and with it
  # shown in none. Each 3-row group fits on a page, so none repeats; shown
  # in every row, the four-line value would be taller than its one-row piece
  # and move the rows, so that case is checked with one-line values below.
  decided <- row_places(src, d$id)
  expect_identical(decided$id, d$id)
  expect_gt(max(decided$page), 3)
  expect_identical(row_places(tell_repeats(src, FALSE), d$id), decided)
  # The same for a table with room for its marks, whose repeats show them.
  d <- subject_groups(c(10, 10))
  src <- typst_table_document(d, "Subject", page = seven_row_page)
  decided <- row_places(src, d$id)
  expect_identical(decided$page, rep(1:3, times = c(7, 7, 6)))
  expect_identical(row_places(tell_repeats(src, TRUE), d$id), decided)
  expect_identical(row_places(tell_repeats(src, FALSE), d$id), decided)
})

# The first line a refused table's compile prints, with every measured
# length written as "<n>pt": the whole message, to compare with one written
# out in full.
refusal_message <- function(compiled) {
  expect_false(compiled$status == 0L)
  expect_null(compiled$pages)
  # Refused by topictable's own check, and nothing else said.
  expect_false(any(grepl("warning", compiled$output, fixed = TRUE)))
  gsub("-?[0-9]+([.][0-9]+)?pt", "<n>pt", compiled$output[[1]])
}

# What each refusal goes on to say can be done.
refusal_ways <- paste(
  "give the table more width, or put topic columns in the heading line",
  "(the topic_layout argument)."
)

test_that("a topic value too tall for a page is refused with what to do", {
  skip_typst_compile_tests()
  d <- data.frame(Treatment = rep(long_value(1), 3), note = "n", id = sprintf("r%03d", 1:3))
  # The fixed columns leave the topic column the width of its longest word,
  # so its value takes five lines.
  w <- c(note = "1.8cm", id = "1.4cm")
  low_page <- "#set page(width: 7cm, height: 4cm, margin: 0.8cm)"
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = low_page, widths = w, topic_continued = NA))),
    paste(
      "error: assertion failed: topictable: a value of the topic column \"Treatment\" is too tall for the page.",
      "A topic value is kept in one piece: this one needs <n>pt and the page has <n>pt for it.",
      "Shorten it,", refusal_ways
    )
  )
  # A table with a caption is named by it.
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = low_page, caption = "Listing of \"things\"", widths = w, topic_continued = NA))),
    paste(
      "error: assertion failed: topictable: in the table \"Listing of \"things\"\", a value of the topic column",
      "\"Treatment\" is too tall for the page.",
      "A topic value is kept in one piece: this one needs <n>pt and the page has <n>pt for it.",
      "Shorten it,", refusal_ways
    )
  )
  # A page with room for the five lines under the header takes it.
  pages <- compile_typst_table(d, "Treatment", page = "#set page(width: 7cm, height: 5cm, margin: 0.8cm)", widths = w, topic_continued = NA)
  expect_topic_column_words(pages, d, "Treatment", continued = "", bottom = 5 / 2.54 * 72 - 22.68)
  # And so does the header layout on the low page.
  expect_silent_typst_compile(compile_typst(typst_table_document(d, "Treatment", page = low_page, widths = w, topic_continued = NA, topic_layout = "header")))
})

test_that("a repeated value whose mark would add a line is shown without it, in a table laid out as without a mark", {
  skip_typst_compile_tests()
  # Four lines fit under the header of this page and a value takes all
  # four: the mark would be a fifth. Each 5-row group is taller than the
  # page, so it breaks after three rows and repeats on the next page.
  d <- data.frame(T1 = rep(long_value(1:2), each = 5), x = sprintf("x%d", 1:10), id = sprintf("r%03d", 1:10))
  w <- c(x = "1.2cm", id = "1.2cm")
  page <- "#set page(width: 7cm, height: 4.2cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "T1", page = page, widths = w)
  expect_identical(
    expect_topic_column_words(pages, d, "T1", continued = "", bottom = 4.2 / 2.54 * 72 - 22.68),
    c(3L, 2L, 3L, 2L)
  )
  with_mark <- word_places(pages)
  expect_identical(word_places(compile_typst_table(d, "T1", page = page, widths = w, topic_continued = NA)), with_mark)
})

test_that("a topic column narrower than a word of its values is refused with what to do", {
  skip_typst_compile_tests()
  d <- data.frame(
    Treatment = rep("Pharmacokinetically equivalent", 3),
    note = "a note long enough to take all the width that its table can give it",
    id = sprintf("r%03d", 1:3)
  )
  narrow_page <- "#set page(width: 7cm, height: 12cm, margin: 0.8cm)"
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = narrow_page, topic_continued = NA))),
    paste(
      "error: assertion failed: topictable: the topic column \"Treatment\" is narrower than the longest word of its",
      "values, which needs <n>pt of <n>pt. Shorten it,", refusal_ways
    )
  )
  expect_identical(
    refusal_message(compile_typst(typst_table_document(d, "Treatment", page = narrow_page, caption = "Listing 2", topic_continued = NA))),
    paste(
      "error: assertion failed: topictable: in the table \"Listing 2\", the topic column \"Treatment\" is narrower",
      "than the longest word of its values, which needs <n>pt of <n>pt. Shorten it,", refusal_ways
    )
  )
  # With room for the word, the value wraps between its words and is right.
  pages <- compile_typst_table(d, "Treatment", page = "#set page(width: 10cm, height: 12cm, margin: 0.8cm)", topic_continued = NA)
  expect_topic_column_words(pages, d, "Treatment", continued = "")
})

test_that("a topic column left no width at all is refused without a negative width", {
  skip_typst_compile_tests()
  d <- data.frame(Subject = rep("S1", 3), note = "n", id = sprintf("r%03d", 1:3))
  # The two fixed columns are as wide as the page's 5.4cm of text.
  expect_identical(
    refusal_message(compile_typst(typst_table_document(
      d, "Subject", page = "#set page(width: 7cm, height: 12cm, margin: 0.8cm)", widths = c(note = "4cm", id = "1.4cm")
    ))),
    paste(
      "error: assertion failed: topictable: the topic column \"Subject\" is narrower than the longest word of its",
      "values, which needs <n>pt where the other columns already take the table's whole width. Shorten it,", refusal_ways
    )
  )
})

test_that("a topic column wide enough for its values and not for the mark repeats them without it", {
  skip_typst_compile_tests()
  d <- data.frame(Subject = rep("S1", 20), note = "n", id = sprintf("r%03d", 1:20))
  # The fixed columns leave the topic column 21pt: "S1" fits it and so does
  # "S1 +", and "S1 (continued)" does not.
  w <- c(note = "2.9cm", id = "1.4cm")
  page <- "#set page(width: 7cm, height: 6.4cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "Subject", page = page, widths = w)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S1", "n", "r008"))
  # Every word is where it is in the table without a mark.
  with_mark <- word_places(pages)
  expect_identical(word_places(compile_typst_table(d, "Subject", page = page, widths = w, topic_continued = NA)), with_mark)
  # A mark that fits beside its value is shown, and moves nothing.
  pages <- compile_typst_table(d, "Subject", page = page, widths = w, topic_continued = "+")
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "+"), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S1", "+", "n", "r008"))
  expect_identical(word_places(pages, drop = "+"), with_mark)
})

test_that("in one column a mark is shown beside the values it fits and left out beside those it does not", {
  skip_typst_compile_tests()
  # The table shares its width out ("1fr"), so it does not ask for room for
  # the marks: the topic column is as wide as its longest value, which has
  # no room for a mark, and the short value has.
  d <- data.frame(
    Group = rep(c("A", "Placebo for the run in"), each = 10),
    time = sprintf("t%d", rep(1:10, 2)),
    id = sprintf("r%03d", 1:20)
  )
  w <- c(time = "1fr", id = "2cm")
  pages <- compile_typst_table(d, "Group", page = seven_row_page, widths = w)
  expect_identical(
    lapply(pages, first_row_line),
    list(
      c("A", "t1", "r001"),
      c("A", "(continued)", "t8", "r008"),
      c("Placebo", "for", "the", "run", "in", "t5", "r015")
    )
  )
  for (page in pages) {
    expect_no_overlap(page)
  }
  with_mark <- word_places(pages, drop = "(continued)")
  expect_identical(word_places(compile_typst_table(d, "Group", page = seven_row_page, widths = w, topic_continued = NA)), with_mark)
})

# A listing of 300 rows as a study report has them: three parts of ten
# subjects of ten rows, with `n_data` numeric columns.
pk_listing <- function(n_data) {
  d <- data.frame(
    Part = rep(c("Part A", "Part B", "Part C"), each = 100),
    Subject = sprintf("S%03d", rep(1:30, each = 10))
  )
  data_cols <- c("Cmax", "Tmax", "AUClast", "AUCinf", "t1/2", "CL/F", "Vz/F", "MRT")
  for (j in seq_len(n_data)) {
    d[[data_cols[[j]]]] <- round(seq_len(300) * 1.2345 * j, 2)
  }
  d
}

# A4 portrait with 2cm margins.
a4_page <- "#set page(paper: \"a4\", margin: 2cm)"

test_that("a listing too wide for its marks is laid out exactly as without a mark", {
  skip_typst_compile_tests()
  # Eight data columns fill the page's width at 10pt. With room kept for
  # the marks, the topic columns would be narrowed, their marked values
  # would wrap, and the listing would take 13 pages for its 8.
  d <- pk_listing(8)
  pages <- compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt")
  expect_identical(length(pages), 8L)
  with_mark <- word_places(pages)
  expect_false("(continued)" %in% with_mark$text)
  # The rows are one line each: four ten-row subjects sit whole on page 1,
  # 166pt apart (places in a PDF are whole points).
  subject_rows <- sort(pages[[1]]$y[pages[[1]]$text %in% d$Subject])
  expect_identical(sort(unique(diff(subject_rows))), 166L)
  expect_identical(word_places(compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt", topic_continued = NA)), with_mark)
})

test_that("a listing with room for its marks shows one on every repeat, with its rows where they are without a mark", {
  skip_typst_compile_tests()
  d <- pk_listing(5)
  pages <- compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt")
  expect_identical(length(pages), 8L)
  # The first row of each page: the number of rows on a page is the number
  # of its lines under the column header.
  rows_per_page <- vapply(pages, function(page) length(unique(page$y)) - 1L, integer(1))
  expect_identical(sum(rows_per_page), 300L)
  first_rows <- cumsum(c(1L, rows_per_page[-8]))
  for (p in 2:8) {
    i <- first_rows[[p]]
    expect_identical(
      first_row_line(pages[[p]]),
      c(
        strsplit(d$Part[[i]], " ", fixed = TRUE)[[1]], if (i %% 100 != 1) "(continued)",
        d$Subject[[i]], if (i %% 10 != 1) "(continued)",
        unname(vapply(names(d)[-(1:2)], function(col) topic_text(d, col, i), character(1)))
      )
    )
  }
  # Each 10-row subject fits on a page, so four subjects (40 rows) sit whole
  # on each page: pages 2-5 and 7-8 repeat their part (page 6 starts Part C
  # at row 201), and no subject splits.
  with_mark <- word_places(pages)
  expect_identical(sum(with_mark$text == "(continued)"), 6L)
  without <- word_places(compile_typst_table(d, c("Part", "Subject"), page = a4_page, size = "10pt", topic_continued = NA))
  heights <- c("page", "text", "y")
  expect_identical(word_places(pages, drop = "(continued)")[heights], without[heights])
  # The room for the marks is in the topic columns: the data columns start
  # further right.
  expect_gt(with_mark$x[match("Cmax", with_mark$text)], without$x[match("Cmax", without$text)])
})

# Texts that Typst markup would not show as they are written. Every
# construct of the markup table of the Typst 0.15 syntax reference, and
# every shorthand of its symbols reference, is here at least once, alone and
# inside a text, with the characters around them that look like markup and
# are not.
markup_triggers <- c(
  # comments, and the term list that a leading slash starts
  "a // b", "// c", "/* c */ d", "a /* c", "/ z", "/ Term: desc", "/", "ng/mL", "term: desc",
  # the line-start markers: heading, bullet list, numbered list
  "= y", "== y", "=", "a = b", "x=1", "=1", "- w", "- 3", "-", "a - b", "+ x", "+", "a + b", "+1",
  "1. x", "12. x", "1.", "a. b", "A. x", "i. x", "1) x", "(1) x",
  # shorthands: dashes, soft hyphen, minus sign, ellipsis, no-break space
  "a--b", "a---b", "x-?y", "-1.5", "a -1", "1-2", "1e-05", "2024-01-05", "a...b", "wait...", "..", ".", "a.",
  "a~b", "~", "~=",
  # smart quotes
  "it's", "'q'", "'", "say \"hi\"", "\"",
  # strong, emphasis, raw, math
  "*b*", "*", "a*b", "_e_", "_", "a_b", "`raw`", "`", "a`b", "$x$", "$", "5$",
  # labels, references, code, escapes, content blocks
  "<lab>", "a <b> c", "<", ">", "<=", ">=", "<-", "->", "=>", "!=", "@ref", "@", "a@b.c", "#let", "#", "#1",
  "a\\b", "\\", "a\\\\b", "\\u{41}", "a [b] c", "[", "]",
  # links
  "https://example.com/x", "http://a.b", "see https://x.y.",
  # punctuation that is not markup, and text outside ASCII
  "100%", "a & b", "a:b", "(c)", "x^2", "a|b", "{x}", "a;b", "!", "\u00b5g/mL", "na\u00efve caf\u00e9", "\u03b1\u2013\u03b2",
  # line ends, which markup shows as one space, as it does a run of spaces:
  # a blank line among them would otherwise end a paragraph, and with it
  # the strong text of a column header or of a heading line
  "a\nb", "a\n\nb", "a\n \nb", "a \r\n\r\n b"
)

# What each text is shown as: its words, one space apart.
markup_shown <- squish(markup_triggers)

test_that("the markup triggers are distinct texts, shown as given but for their line ends", {
  expect_identical(anyDuplicated(markup_triggers), 0L)
  expect_identical(markup_shown[markup_shown != markup_triggers], rep("a b", 4))
})

test_that("a data cell shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(id = sprintf("r%03d", seq_along(markup_triggers)), value = markup_triggers)
  page <- compile_typst_table(d, page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  expect_identical(unname(shown), markup_shown)
})

test_that("a number shows a minus sign, and a text or a date the hyphen-minus it has", {
  skip_typst_compile_tests()
  d <- data.frame(
    id = c("r001", "r002", "r003", "r004"),
    whole = c(-3L, 4L, NA, -20L),
    real = c(-1.5, 1e-10, -1e-10, NA),
    text = c("-1.5", "x -2", "1e-10", NA),
    date = as.Date(c("2024-01-05", "1999-12-31", NA, "2000-02-29"))
  )
  page <- compile_typst_table(d, page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  # U+2212 for the sign of a number and of its exponent, in the integer and
  # the double column; the same characters in a text are a hyphen-minus, as
  # are those of a date. A missing value is an empty cell.
  expect_identical(
    unname(shown),
    c(
      "\u22123 \u22121.5 -1.5 2024-01-05",
      "4 1e\u221210 x -2 1999-12-31",
      "\u22121e\u221210 1e-10",
      "\u221220 2000-02-29"
    )
  )
})

test_that("a numeric topic column shows a minus sign, in its column and in the heading line", {
  skip_typst_compile_tests()
  d <- data.frame(Change = rep(c(-2.5, 1e-10), each = 2), time = c("t1", "t2", "t1", "t2"), id = sprintf("r%03d", 1:4))
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  expect_identical(row_line(page, "r001"), c("\u22122.5", "t1", "r001"))
  expect_identical(row_line(page, "r003"), c("1e\u221210", "t1", "r003"))
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)", topic_layout = "header", topic_labels = TRUE)[[1]]
  expect_identical(heading_lines(page, d$id), c("Change: \u22122.5", "Change: 1e\u221210"))
  # A topic column of text that reads as a number keeps its hyphen-minus.
  d$Change <- rep(c("-2.5", "1e-10"), each = 2)
  page <- compile_typst_table(d, "Change", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)", topic_layout = "header", topic_labels = TRUE)[[1]]
  expect_identical(heading_lines(page, d$id), c("Change: -2.5", "Change: 1e-10"))
})

test_that("a topic value in its column shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(topic = markup_triggers, id = sprintf("r%03d", seq_along(markup_triggers)))
  page <- compile_typst_table(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)", topic_continued = NA)[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  expect_identical(unname(shown), markup_shown)
})

test_that("a topic value in the heading line shows every text as the characters given", {
  skip_typst_compile_tests()
  d <- data.frame(topic = markup_triggers, id = sprintf("r%03d", seq_along(markup_triggers)))
  page <- compile_typst_table(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)", topic_layout = "header")[[1]]
  # Under the column header, a heading line and then its row, for each row.
  heights <- sort(unique(page$y))
  expect_identical(length(heights), 1L + 2L * nrow(d))
  expect_identical(vapply(heights[2 * seq_len(nrow(d)) + 1], function(y) line_text(page, y), character(1)), d$id)
  shown <- vapply(heights[2 * seq_len(nrow(d))], function(y) line_text(page, y), character(1))
  expect_identical(shown, markup_shown)
})

test_that("a column header shows every text as the characters given", {
  skip_typst_compile_tests()
  ids <- sprintf("c%03d", seq_along(markup_triggers))
  d <- as.data.frame(as.list(stats::setNames(ids, markup_triggers)), check.names = FALSE)
  page <- compile_typst_table(d, page = "#set page(width: 1200cm, height: auto, margin: 0.8cm)")[[1]]
  # A column starts where its cell does: the cells are left-aligned.
  row <- page[page$text %in% ids, ]
  expect_identical(row$text[order(row$x)], ids)
  left <- sort(row$x)
  header <- page[page$y == min(page$y), ]
  column <- findInterval(header$x, left - 1)
  shown <- vapply(
    seq_along(ids),
    function(j) paste(header$text[column == j][order(header$x[column == j])], collapse = " "),
    character(1)
  )
  expect_identical(shown, markup_shown)
})

test_that("a repeated topic value, hidden and shown, takes every text as the characters given", {
  skip_typst_compile_tests()
  # A group of two rows for each text, each a document of one page. The
  # second row's cell holds the text hidden, and shows it over the hidden
  # copy when it starts a page.
  ids <- sprintf("r%03d", seq_along(markup_triggers))
  tables <- lapply(seq_along(markup_triggers), function(k) {
    d <- data.frame(topic = rep(markup_triggers[[k]], 2), id = c(sprintf("q%03d", k), ids[[k]]))
    typst_table_document(d, "topic", page = "#set page(width: 16cm, height: 10cm, margin: 0.8cm)", topic_continued = NA)
  })
  # As written: the hidden text compiles, and the second row shows its id
  # alone.
  hidden <- compile_typst(unlist(tables))
  expect_silent_typst_compile(hidden)
  expect_identical(length(hidden$pages), length(markup_triggers))
  second_rows <- vapply(
    seq_along(ids),
    function(k) line_text(hidden$pages[[k]], hidden$pages[[k]]$y[hidden$pages[[k]]$text == ids[[k]]], drop = ids[[k]]),
    character(1)
  )
  expect_identical(second_rows, rep("", length(ids)))
  # Made to show its repeat, as if it started a page: the text as given.
  shown <- compile_typst(unlist(lapply(tables, function(src) tell_repeats(src, TRUE))))
  expect_silent_typst_compile(shown)
  second_rows <- vapply(
    seq_along(ids),
    function(k) line_text(shown$pages[[k]], shown$pages[[k]]$y[shown$pages[[k]]$text == ids[[k]]], drop = ids[[k]]),
    character(1)
  )
  expect_identical(second_rows, markup_shown)
})

test_that("the continuation mark shows every text as the characters given", {
  skip_typst_compile_tests()
  # One table of two rows for each mark, each a document of one page; the
  # second row's cell is made to show its repeat, as if it started a page.
  ids <- sprintf("r%03d", seq_along(markup_triggers))
  tables <- lapply(seq_along(markup_triggers), function(k) {
    d <- data.frame(topic = c("value", "value"), id = c(sprintf("q%03d", k), ids[[k]]))
    src <- typst_table_document(d, "topic", page = "#set page(width: 16cm, height: auto, margin: 0.8cm)", topic_continued = markup_triggers[[k]])
    tell_repeats(src, TRUE)
  })
  # Compiled as one: each document's page setup starts a new page.
  compiled <- compile_typst(unlist(tables))
  expect_silent_typst_compile(compiled)
  expect_identical(length(compiled$pages), length(markup_triggers))
  shown <- vapply(
    seq_along(ids),
    function(k) {
      page <- compiled$pages[[k]]
      line_text(page, page$y[page$text == ids[[k]]], drop = c(ids[[k]], "value"))
    },
    character(1)
  )
  expect_identical(shown, markup_shown)
})

test_that("a heading line names a value of only a no-break space as blank", {
  skip_typst_compile_tests()
  d <- subject_groups(c(3, 3, 3))
  d$Subject <- rep(c("S01", " ", "S03"), each = 3)
  pages <- compile_typst_table(d, "Subject", page = "#set page(width: 14cm, height: 12cm, margin: 0.8cm)", topic_layout = "header")
  expect_topic_lines(pages, d, "Subject", continued = "(continued)", heading = 1L)
  expect_identical(heading_lines(pages[[1]], d$id), c("S01", "(blank)", "S03"))
})

test_that("a topic header line names a missing and an empty value, and compiles without a warning", {
  skip_typst_compile_tests()
  d <- data.frame(
    Part = rep(c("P1", NA), times = c(12, 6)),
    Subject = rep(c("S01", "", NA, "S01", NA), times = c(4, 4, 4, 3, 3)),
    time = sprintf("t%d", sequence(c(4, 4, 4, 3, 3))),
    id = sprintf("r%03d", 1:18)
  )
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page, topic_layout = "header")
  expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)", heading = 2L)
  lines <- unlist(lapply(pages, function(page) vapply(sort(unique(page$y)), function(y) line_text(page, y), character(1))))
  expect_identical(
    unique(sub(" (continued)", "", lines[!grepl("r[0-9]{3}$", lines) & lines != "time id"], fixed = TRUE)),
    c("P1, S01", "P1, (blank)", "P1, (missing)", "(missing), S01", "(missing), (missing)")
  )
  # With labels, a line says which value it is that the table lacks.
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page, topic_layout = "header", topic_labels = TRUE)
  expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)", heading = 2L, labels = TRUE)
})

# A table of one-line rows with three topic columns: two parts, each with
# two treatments, each with subjects of five or six rows.
part_treatment_subject <- function() {
  sizes <- c(5, 6, 5, 6, 5, 6, 5)
  data.frame(
    Part = rep(c("P1", "P2"), times = c(22, 16)),
    Treatment = rep(c("10mg", "20mg", "10mg", "20mg"), times = c(11, 11, 11, 5)),
    Subject = rep(sprintf("S%02d", c(1, 2, 1, 2, 1, 2, 1)), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(sum(sizes)))
  )
}

test_that("one topic column in the heading line and two as columns repeat together on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  pages <- compile_typst_table(
    d, c("Part", "Treatment", "Subject"), page = seven_row_page,
    topic_layout = c("header", "column", "column"), topic_labels = TRUE
  )
  rows_per_page <- expect_topic_lines(
    pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 1L, labels = TRUE
  )
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
  # Page 2, spelled out: the heading line and Treatment continue while S02
  # (6 rows) moves whole to the top of page 2.
  lines <- vapply(sort(unique(pages[[2]]$y)), function(y) line_text(pages[[2]], y), character(1))
  expect_identical(
    lines[1:3],
    c("Treatment Subject time id", "Part: P1 (continued)", "10mg (continued) S02 t1 r006")
  )
  # Where part P2 starts, its line is new and the columns start again:
  # treatment 10mg and subject S01 are printed although the rows above
  # them, in P1, have a treatment and a subject too.
  page <- Filter(function(page) "r023" %in% page$text, pages)[[1]]
  lines <- vapply(sort(unique(page$y)), function(y) line_text(page, y), character(1))
  expect_identical(lines[which(lines == "Part: P2") + 1], "10mg S01 t1 r023")
})

test_that("two topic columns in the heading line and one as a column repeat together on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  pages <- compile_typst_table(
    d, c("Part", "Treatment", "Subject"), page = seven_row_page,
    topic_layout = c(Part = "header", Treatment = "header", Subject = "column")
  )
  rows_per_page <- expect_topic_lines(pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 2L)
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
  lines <- vapply(sort(unique(pages[[2]]$y)), function(y) line_text(pages[[2]], y), character(1))
  expect_identical(lines[1:3], c("Subject time id", "P1, 10mg (continued)", "S02 t1 r006"))
})

test_that("every topic column in the heading line repeats the line on a new page", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  pages <- compile_typst_table(
    d, c("Part", "Treatment", "Subject"), page = seven_row_page,
    topic_layout = "header", topic_labels = TRUE
  )
  rows_per_page <- expect_topic_lines(
    pages, d, c("Part", "Treatment", "Subject"), continued = "(continued)", heading = 3L, labels = TRUE
  )
  expect_gt(length(pages), 5)
  expect_gt(min(rows_per_page[-length(rows_per_page)]), 3L)
})

test_that("a heading line has no mark where its group starts and the mark once on each page it is repeated on", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page, topic_layout = "header")
  expect_topic_lines(pages, d, "Subject", continued = "(continued)", heading = 1L)
  expect_identical(
    lapply(pages, heading_lines, ids = d$id),
    list("S01", c("S01 (continued)", "S02"), "S02 (continued)", "S02 (continued)")
  )
  # Another mark, and none.
  pages <- compile_typst_table(d, "Subject", page = seven_row_page, topic_layout = "header", topic_continued = "(more to come)")
  expect_topic_lines(pages, d, "Subject", continued = "(more to come)", heading = 1L)
  expect_identical(heading_lines(pages[[2]], d$id), c("S01 (more to come)", "S02"))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page, topic_layout = "header", topic_continued = NA)
  expect_topic_lines(pages, d, "Subject", continued = "", heading = 1L)
  expect_identical(
    lapply(pages, heading_lines, ids = d$id),
    list("S01", c("S01", "S02"), "S02", "S02")
  )
})

test_that("a table with room for a long mark gives its topic column that room on every page, and no other", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page, topic_continued = "(continued from the page before)")
  expect_identical(
    expect_topic_lines(pages, d, "Subject", continued = "(continued from the page before)"),
    c(7L, 7L, 6L)
  )
  # The column after the topic column starts at the same place on a page
  # with a repeat as on the page without one.
  time_x <- vapply(pages, function(page) page$x[page$text == "time"], numeric(1))
  expect_identical(time_x, rep(time_x[[1]], 3))
  expect_identical(first_row_line(pages[[2]]), c("S01", "(continued", "from", "the", "page", "before)", "t8", "r008"))
  # It starts where the marked value ends, the two cells' insets (10pt)
  # further right; places in a PDF are whole points.
  mark_end <- pages[[2]][pages[[2]]$text == "before)", ]
  expect_lte(abs(time_x[[1]] - (mark_end$x + mark_end$width) - 10), 1)
  # The rows are where they are without a mark.
  with_mark <- word_places(pages, drop = c("(continued", "from", "the", "page", "before)"))
  without <- word_places(compile_typst_table(d, "Subject", page = seven_row_page, topic_continued = NA))
  heights <- c("page", "text", "y")
  expect_identical(with_mark[heights], without[heights])
})

test_that("a table without room for a long mark repeats its values without it, laid out as without a mark", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  page <- "#set page(width: 6cm, height: 6.4cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "Subject", page = page, topic_continued = "(continued from the page before)")
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = ""), c(7L, 7L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S01", "t8", "r008"))
  expect_identical(word_places(compile_typst_table(d, "Subject", page = page, topic_continued = NA)), word_places(pages))
})

# A table of twelve one-line rows with two topic columns: two parts of two
# subjects of three rows.
part_subject <- function() {
  data.frame(
    Part = rep(c("P1", "P2"), each = 6),
    Subject = rep(c("S01", "S02", "S01", "S02"), each = 3),
    time = sprintf("t%d", rep(1:3, 4)),
    id = sprintf("r%03d", 1:12)
  )
}

# The three forms of a table with two topic columns.
two_topic_layouts <- list("column", "header", c("header", "column"))

# The width of the Subject column in `word_places()`: from its header to
# the header of the column after it.
subject_column_width <- function(places) {
  places$x[match("time", places$text)] - places$x[match("Subject", places$text)]
}

test_that("a table of one page with room for its marks has every line at the same height as without a mark", {
  skip_typst_compile_tests()
  page <- "#set page(width: 14cm, height: 12cm, margin: 0.8cm)"
  heights <- c("page", "text", "y")
  for (layout in two_topic_layouts) {
    d <- part_subject()
    with_mark <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page, topic_layout = layout))
    without <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page, topic_layout = layout, topic_continued = NA))
    expect_identical(max(with_mark$page), 1L)
    expect_identical(with_mark[heights], without[heights])
    # The room is there: a subject's column, from its header to the next
    # one, is wider by what "S01 (continued)" has over "Subject" in bold
    # (28pt; places in a PDF are whole points).
    if (!identical(layout, "header")) {
      expect_lte(abs(subject_column_width(with_mark) - subject_column_width(without) - 28), 1)
    }
  }
})

test_that("a table of one page without room for its marks has every word where it is without a mark", {
  skip_typst_compile_tests()
  # The note takes all the width the page has, in each of the three forms.
  page <- "#set page(width: 10cm, height: 24cm, margin: 0.8cm)"
  for (layout in two_topic_layouts) {
    d <- part_subject()
    d <- cbind(d[c("Part", "Subject", "time")], note = "a note long enough to take all the width its table can give it", d["id"])
    with_mark <- word_places(compile_typst_table(d, c("Part", "Subject"), page = page, topic_layout = layout))
    expect_identical(with_mark, word_places(compile_typst_table(d, c("Part", "Subject"), page = page, topic_layout = layout, topic_continued = NA)))
    expect_identical(max(with_mark$page), 1L)
  }
})

# The setup of a page 12cm high whose text is hyphenated.
hyphenating_page <- function(width) {
  c(sprintf("#set page(width: %scm, height: 12cm, margin: 0.8cm)", width), "#set text(lang: \"en\", hyphenate: true)")
}

test_that("a topic value is not hyphenated, so a document that hyphenates is refused or laid out the same", {
  skip_typst_compile_tests()
  d <- data.frame(
    Treatment = rep("Pharmacokinetically equivalent", 3),
    note = "a note long enough to take all the width that its table can give it",
    id = sprintf("r%03d", 1:3)
  )
  # Hyphenated, the long word would fit its column; a topic cell keeps it
  # whole, and the table is refused as in a document that does not hyphenate.
  compiled <- compile_typst(typst_table_document(d, "Treatment", page = hyphenating_page(7), topic_continued = NA))
  expect_false(compiled$status == 0L)
  expect_match(compiled$output[[1]], "topictable: the topic column \"Treatment\" is narrower than the longest word of its values")
  # With room for the word the value breaks between its words only.
  pages <- compile_typst_table(d, "Treatment", page = hyphenating_page(10), topic_continued = NA)
  expect_topic_column_words(pages, d, "Treatment", continued = "")
  expect_true(all(c("Pharmacokinetically", "equivalent") %in% pages[[1]]$text))
})

# Topic values of one to four lines in a column about 2.5cm wide, the
# shortest among the longest. Their last lines are of every length, so some
# have room for a mark and some have none.
wrapping_values <- function() {
  words <- c("lorem", "ipsum", "dolor", "sit", "amet", "consectetur", "adipiscing", "elit")
  n_words <- c(4, 0, 6, 1, 7, 2, 5, 3)
  vapply(1:8, function(k) paste(c(sprintf("G%d", k), words[seq_len(n_words[[k]])]), collapse = " "), character(1))
}

test_that("across page sizes a table is refused or laid out with the mark exactly as without it, its marks in their column", {
  skip_typst_compile_tests()
  # Wrapped topic values on pages that hold from one of them to a few.
  d <- data.frame(T1 = rep(wrapping_values(), each = 3), x = sprintf("x%d", 1:24), id = sprintf("r%03d", 1:24))
  w <- c(x = "1.2cm", id = "1.2cm")
  cases <- merge(data.frame(width = c(6.5, 7, 8)), data.frame(height = seq(3.4, 5, by = 0.4)))
  refused <- logical(nrow(cases))
  repeats <- integer(nrow(cases))
  marks <- integer(nrow(cases))
  for (idx in seq_len(nrow(cases))) {
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", cases$width[[idx]], cases$height[[idx]])
    compiled <- compile_typst(typst_table_document(d, "T1", page = page, widths = w))
    without <- compile_typst(typst_table_document(d, "T1", page = page, widths = w, topic_continued = NA))
    refused[[idx]] <- compiled$status != 0L
    if (refused[[idx]]) {
      # For a value, and so without the mark too, in the same words.
      expect_match(compiled$output[[1]], "^error: assertion failed: topictable: ")
      expect_false(any(grepl("warning", compiled$output, fixed = TRUE)))
      expect_identical(compiled$output[[1]], without$output[[1]])
    } else {
      expect_silent_typst_compile(compiled)
      expect_silent_typst_compile(without)
      # But for its marks, the table is the one without a mark, word for
      # word and place for place.
      expect_identical(word_places(compiled$pages, drop = "(continued)"), word_places(without$pages))
      # The margin is 0.8cm (22.68pt) above the page's end. A row ends with
      # its cell's bottom inset (5pt) under its text, so text within 3pt of
      # the margin belongs to a row that runs past it (a word's box in the
      # PDF reaches about 1pt below its line).
      bottom <- cases$height[[idx]] / 2.54 * 72 - 22.68
      for (words in compiled$pages) {
        expect_no_overlap(words)
        expect_lte(max(words$y + words$height), bottom - 3)
        mark <- words[words$text == "(continued)", ]
        # A mark ends in its own cell: the next column's text starts at its
        # header, the two cells' insets (10pt) further right.
        next_column <- words$x[words$text == "x" & words$y == min(words$y)]
        expect_true(all(mark$x + mark$width <= next_column - 9))
        # It stands on a line of its value, right of a word of it.
        beside <- vapply(seq_len(nrow(mark)), function(m) any(words$y == mark$y[[m]] & words$x < mark$x[[m]]), logical(1))
        expect_true(all(beside))
        marks[[idx]] <- marks[[idx]] + nrow(mark)
        # The page's first row shows a repeat unless it starts a group of
        # three.
        first_row <- min(match(words$text, d$id), na.rm = TRUE)
        repeats[[idx]] <- repeats[[idx]] + (first_row %% 3 != 1)
      }
    }
  }
  # Of the fifteen page sizes, four are too low for a value and are refused.
  # At heights >= 4.2cm (nine sizes) every 3-row group fits on one page so no
  # group splits; at height = 3.8cm (widths 7cm and 8cm) all eight 3-row
  # groups exceed the page and repeat once each (16 repeats, 6 with room for
  # the mark).
  expect_identical(sum(refused), 4L)
  expect_identical(sum(repeats), 16L)
  expect_identical(sum(marks), 6L)
})

test_that("tables that follow each other in a document each repeat their own values, on pages they share", {
  skip_typst_compile_tests()
  # Three tables, one after the other, each in a breakable figure: topic
  # column; heading line over a topic column; heading line, without a mark.
  # Each table's leading group exceeds a page so it breaks across pages and
  # repeats its own values while sharing pages with its neighbours.
  by_subject <- subject_groups(9)
  by_subject$id <- sprintf("a%03d", 1:9)
  by_group <- data.frame(
    Part = rep(c("P1", "P2"), times = c(7, 1)),
    Group = rep("G1", 8),
    dose = sprintf("d%d", sequence(c(7, 1))),
    id = sprintf("b%03d", 1:8)
  )
  by_arm <- data.frame(Arm = rep(c("X1", "X2"), times = c(8, 4)), visit = sprintf("v%d", sequence(c(8, 4))), id = sprintf("c%03d", 1:12))
  compiled <- compile_typst(c(
    typst_table_document(by_subject, "Subject", page = seven_row_page),
    # Without the page setup, which would start a new page.
    typst_table_document(by_group, c("Part", "Group"), topic_layout = c("header", "column"), topic_labels = TRUE)[-(1:3)],
    typst_table_document(by_arm, "Arm", topic_layout = "header", topic_continued = NA)[-(1:3)]
  ))
  expect_silent_typst_compile(compiled)
  pages <- compiled$pages
  # Each table has a word in its column header that the others have not.
  rows_by_subject <- expect_topic_lines(
    table_parts(pages, "Subject", c("Group", "visit")), by_subject, "Subject", continued = "(continued)"
  )
  rows_by_group <- expect_topic_lines(
    table_parts(pages, "Group", c("Subject", "visit")), by_group, c("Part", "Group"),
    continued = "(continued)", heading = 1L, labels = TRUE
  )
  rows_by_arm <- expect_topic_lines(table_parts(pages, "visit", c("Subject", "Group")), by_arm, "Arm", continued = "", heading = 1L)
  # Every table runs over a page break, and the second shares a page with the
  # first and with the third.
  expect_identical(rows_by_subject, c(7L, 2L))
  expect_identical(sum(rows_by_group), 8L)
  expect_gt(length(rows_by_group), 1L)
  expect_identical(sum(rows_by_arm), 12L)
  expect_gt(length(rows_by_arm), 1L)
  expect_true(any(pages_with(pages, by_subject) & pages_with(pages, by_group)))
  expect_true(any(pages_with(pages, by_group) & pages_with(pages, by_arm)))
  # The two marked tables show their marks on their repeats, and by_arm has
  # none.
  expect_identical(sum(word_places(table_parts(pages, "Subject", c("Group", "visit")))$text == "(continued)"), 1L)
  expect_identical(sum(word_places(table_parts(pages, "Group", c("Subject", "visit")))$text == "(continued)"), 2L)
  expect_identical(sum(word_places(table_parts(pages, "visit", c("Subject", "Group")))$text == "(continued)"), 0L)
})

test_that("a table over pages repeats its own values under a table in the page header", {
  skip_typst_compile_tests()
  # The table in the page header is written again on every page, so in the
  # order of the document its rows lie among the rows of the table under it.
  site <- data.frame(Site = c("H1", "H2", "H3"), hx = c("u", "v", "w"), id = sprintf("h%d", 1:3))
  d <- data.frame(
    Group = sprintf("G%d", (0:39) %/% 12 + 1), Subject = sprintf("S%02d", (0:39) %/% 4 + 1),
    x = sprintf("x%d", 1:40), id = sprintf("r%03d", 1:40)
  )
  page <- c("#set page(width: 10cm, height: 9cm, margin: (top: 3.6cm, rest: 0.8cm), header: [", typst_table_source(site, "Site"), "])")
  pages <- compile_typst_table(d, c("Group", "Subject"), page = page)
  # Seven rows fit a page, so each 4-row subject moves whole (one per page
  # across ten pages) while the 12-row outer groups break between subjects.
  expect_identical(
    expect_topic_lines(table_parts(pages, "Subject", character(0)), d, c("Group", "Subject"), continued = "(continued)"),
    rep(4L, 10)
  )
  expect_identical(row_line(pages[[5]], "r017"), c("G2", "(continued)", "S05", "x17", "r017"))
  # The table of the header is whole on every page, each of its groups one
  # row.
  for (p in seq_along(pages)) {
    expect_identical(expect_topic_lines(table_parts(pages[p], "Site", "Subject"), site, "Site", continued = "(continued)"), 3L)
  }
})

test_that("a heading line is marked as a repeat of its own table's line, with heading-line tables in the page header and footer", {
  skip_typst_compile_tests()
  # The tables of the page header and footer are written again on every
  # page, so their heading lines lie among the body table's in the order of
  # the document. The body's line repeated at the top of a page has the mark
  # exactly where its group began on an earlier page; theirs never have it.
  top <- data.frame(Site = "Top", hx = c("u", "v"), id = c("h1", "h2"))
  bottom <- data.frame(Site = "Bottom", fx = c("u", "v"), id = c("f1", "f2"))
  d <- data.frame(Group = rep(c("B1", "B2", "B3"), each = 14), x = sprintf("x%d", 1:42), id = sprintf("r%03d", 1:42))
  page <- c(
    "#set page(width: 10cm, height: 10cm, margin: (x: 0.8cm, y: 2.6cm), header: [",
    typst_table_source(top, "Site", topic_layout = "header"), "], footer: [", typst_table_source(bottom, "Site", topic_layout = "header"), "])"
  )
  pages <- compile_typst_table(d, "Group", page = page, topic_layout = "header")
  expect_gt(length(pages), 3L)
  first_of_group <- d$id[!duplicated(d$Group)]
  for (p in seq_along(pages)) {
    lines <- vapply(sort(unique(pages[[p]]$y)), function(y) line_text(pages[[p]], y), character(1))
    expect_identical(lines[grepl("^(Top|Bottom)", lines)], c("Top", "Bottom"))
    rows <- pages[[p]][pages[[p]]$text %in% d$id, ]
    top_row <- rows$text[which.min(rows$y)]
    continuing <- !(top_row %in% first_of_group)
    expected <- c(
      if (continuing) paste(d$Group[d$id == top_row], "(continued)"),
      d$Group[d$id %in% intersect(rows$text, first_of_group)]
    )
    expect_identical(lines[grepl("^B[0-9]", lines)], expected)
  }
})

test_that("a table reads its own rows' markers, and nothing else that has their label", {
  skip_typst_compile_tests()
  # A raw column whose every cell holds metadata with the label of the
  # markers: without a value, and with the fields of a marker. Each shows
  # "x".
  d <- data.frame(
    Arm = rep(c("A", "B", "C", "D", "E"), each = 5)[1:24],
    mark = rep(c("#metadata(none)<topictable-topic-row>x", "#metadata((table: none, row: 1))<topictable-topic-row>x"), 12),
    id = sprintf("r%03d", 1:24)
  )
  shown <- d
  shown$mark <- "x"
  pages <- compile_typst_table(d, "Arm", page = "#set page(width: 10cm, height: 7cm, margin: 0.8cm)", raw_cols = "mark")
  expect_identical(expect_topic_lines(pages, shown, "Arm", continued = "(continued)"), c(5L, 5L, 5L, 5L, 4L))
  expect_identical(row_line(pages[[2]], "r006"), c("B", "x", "r006"))
  # The document's own metadata with that label, before, between and after
  # two tables; the tables are the two of a document without it. With the
  # document's four there is one such element for each row of each table.
  first <- data.frame(Arm = rep(c("A", "B"), each = 6), visit = sprintf("v%d", 1:12), id = sprintf("a%03d", 1:12))
  second <- data.frame(Dose = rep(c("D1", "D2"), each = 5), time = sprintf("t%d", 1:10), id = sprintf("b%03d", 1:10))
  setup <- c("#set page(width: 10cm, height: 6.4cm, margin: 0.8cm)", "#set text(size: 9pt)")
  count <- "#context [labelled #query(<topictable-topic-row>).len()]"
  with_metadata <- compile_typst(c(
    setup,
    "#metadata(none)<topictable-topic-row>",
    typst_table_source(first, "Arm"),
    "#metadata(1)<topictable-topic-row>",
    "#metadata((table: 1, row: 1))<topictable-topic-row>",
    typst_table_source(second, "Dose"),
    "#metadata((row: 2))<topictable-topic-row>",
    count
  ))
  expect_silent_typst_compile(with_metadata)
  without <- compile_typst(c(setup, typst_table_source(first, "Arm"), typst_table_source(second, "Dose"), count))
  expect_silent_typst_compile(without)
  expect_identical(word_places(with_metadata$pages, drop = "26"), word_places(without$pages, drop = "22"))
  expect_identical(sum(word_places(with_metadata$pages)$text == "26"), 1L)
  expect_identical(sum(word_places(without$pages)$text == "22"), 1L)
  expect_identical(expect_topic_lines(table_parts(without$pages, "Arm", "Dose"), first, "Arm", continued = "(continued)"), c(6L, 6L))
  expect_identical(
    expect_topic_lines(table_parts(without$pages, "Dose", c("Arm", "labelled")), second, "Dose", continued = "(continued)"),
    c(5L, 5L)
  )
})

test_that("a topic table inside a cell of another topic table fails to compile with the documented error", {
  skip_typst_compile_tests()
  msg <- "topictable: a topic table cannot be placed inside a cell of another topic table"
  inner <- data.frame(Lot = sprintf("L%d", 1:6), n = sprintf("n%d", 1:6))
  d <- data.frame(Arm = "A", detail = "none", id = sprintf("r%03d", 1:10))
  d$detail[[1]] <- paste(typst_table_source(inner, "Lot", topic_continued = "(more)"), collapse = "\n")
  page <- "#set page(width: 10cm, height: 9cm, margin: 0.8cm)"
  compiled <- compile_typst(typst_table_document(d, "Arm", page = page, raw_cols = "detail"))
  expect_false(compiled$status == 0L)
  expect_null(compiled$pages)
  expect_true(any(grepl(msg, compiled$output, fixed = TRUE)))
  # Also refused in heading-line (even without continuation marks), auto, and
  # page-wrapper forms.
  d_hdr <- data.frame(Arm = "A", detail = "none", id = sprintf("r%03d", 1:4))
  d_hdr$detail[[1]] <- paste(
    typst_table_source(inner, "Lot", topic_layout = "header", topic_continued = NA),
    collapse = "\n"
  )
  for (outer_layout in list("column", "header", "auto")) {
    res <- compile_typst(typst_table_document(
      d_hdr, "Arm", page = page, topic_layout = outer_layout, topic_continued = NA, raw_cols = "detail"
    ))
    expect_false(res$status == 0L)
    expect_null(res$pages)
    expect_true(any(grepl(msg, res$output, fixed = TRUE)))
  }
  wrapped <- compile_typst(typst_page_document(
    list(topic_table(d, "Arm", raw_cols = "detail")),
    page = page
  ))
  expect_false(wrapped$status == 0L)
  expect_null(wrapped$pages)
  expect_true(any(grepl(msg, wrapped$output, fixed = TRUE)))
})

test_that("a plain Typst table inside a topic table's cell and a topic table inside a plain table's cell still work", {
  skip_typst_compile_tests()
  page <- "#set page(width: 10cm, height: 9cm, margin: 0.8cm)"
  # A plain Typst table (no topic columns) inside a topic table's cell: the
  # outer topic table breaks after row 5 and repeats on row 6 as usual.
  plain_inner <- data.frame(Lot = sprintf("L%d", 1:6), n = sprintf("n%d", 1:6))
  d_outer <- data.frame(Arm = "A", detail = "none", id = sprintf("r%03d", 1:10))
  d_outer$detail[[1]] <- paste(typst_table_source(plain_inner), collapse = "\n")
  pages <- compile_typst_table(d_outer, "Arm", page = page, raw_cols = "detail")
  expect_identical(lapply(pages, function(pg) pg$text[pg$text %in% d_outer$id]), list(d_outer$id[1:5], d_outer$id[6:10]))
  expect_identical(row_line(pages[[2]], "r006"), c("A", "(continued)", "none", "r006"))
  expect_identical(sum(word_places(pages)$text == "(continued)"), 1L)
  expect_identical(word_places(pages)$text[word_places(pages)$text %in% plain_inner$Lot], plain_inner$Lot)
  for (pg in pages) {
    expect_no_overlap(pg)
  }
  # A hand-written plain Typst #table(...) inside a topic table's cell.
  d_raw <- data.frame(Arm = rep(c("A", "B"), each = 4), detail = "none", id = sprintf("r%03d", 1:8))
  d_raw$detail[[1]] <- "#table(columns: 2, [p1], [q1], [p2], [q2])"
  pages_raw <- compile_typst_table(d_raw, "Arm", page = page, raw_cols = "detail")
  expect_identical(unlist(lapply(pages_raw, function(pg) pg$text[pg$text %in% d_raw$id])), d_raw$id)
  expect_true(all(c("p1", "q1", "p2", "q2") %in% word_places(pages_raw)$text))
  for (pg in pages_raw) {
    expect_no_overlap(pg)
  }
  # A topic table inside a plain Typst table's cell (with 1fr width so it can
  # break across pages and show its continuation mark).
  inner_long <- data.frame(Lot = rep("L1", 9), val = sprintf("v%d", 1:9), id = sprintf("i%02d", 1:9))
  in_plain_doc <- c(
    "#set page(width: 12cm, height: 6.4cm, margin: 0.8cm)",
    "#set text(size: 9pt)",
    "#table(",
    "  columns: (auto, 1fr),",
    "  table.header(repeat: true, [*Section*], [*Detail*]),",
    "  [One], [",
    typst_table_source(inner_long, "Lot"),
    "  ],",
    ")"
  )
  compiled_in_plain <- compile_typst(in_plain_doc)
  expect_silent_typst_compile(compiled_in_plain)
  expect_identical(length(compiled_in_plain$pages), 2L)
  expect_identical(
    unlist(lapply(compiled_in_plain$pages, function(pg) pg$text[pg$text %in% inner_long$id])),
    inner_long$id
  )
  expect_false("(continued)" %in% compiled_in_plain$pages[[1]]$text)
  expect_true("(continued)" %in% compiled_in_plain$pages[[2]]$text)
  expect_identical(sum(word_places(compiled_in_plain$pages)$text == "L1"), 2L)
  for (pg in compiled_in_plain$pages) {
    expect_no_overlap(pg)
  }
  # A topic table inside an automatic-width cell of a plain topic_table().
  inner_short <- data.frame(Lot = rep(c("L1", "L2"), each = 2), val = sprintf("v%d", 1:4), id = sprintf("j%02d", 1:4))
  plain_outer <- data.frame(
    Section = c("One", "Two"),
    detail = c(paste(typst_table_source(inner_short, "Lot"), collapse = "\n"), "plain")
  )
  pages_auto <- compile_typst_table(
    plain_outer,
    page = "#set page(width: 12cm, height: 10cm, margin: 0.8cm)",
    raw_cols = "detail"
  )
  expect_identical(length(pages_auto), 1L)
  expect_identical(pages_auto[[1]]$text[pages_auto[[1]]$text %in% inner_short$id], inner_short$id)
  expect_identical(sum(pages_auto[[1]]$text == "L1"), 1L)
  expect_identical(sum(pages_auto[[1]]$text == "L2"), 1L)
  expect_true(all(c("One", "Two", "plain") %in% pages_auto[[1]]$text))
  expect_no_overlap(pages_auto[[1]])
})

test_that("a table printed twice in a document repeats its values in each place it is printed", {
  skip_typst_compile_tests()
  # The same content twice, the second time 2cm down a new page: its rows
  # break over the pages at other rows than those of the first.
  d <- data.frame(Arm = rep(c("A", "B"), times = c(5, 9)), visit = sprintf("v%d", 1:14), id = sprintf("r%03d", 1:14))
  compiled <- compile_typst(c(
    "#set page(width: 10cm, height: 6.4cm, margin: 0.8cm)", "#set text(size: 9pt)",
    "#let twice = [", typst_table_source(d, "Arm"), "]",
    "#twice", "#pagebreak()", "#v(2cm)", "#twice"
  ))
  expect_silent_typst_compile(compiled)
  expect_identical(expect_topic_lines(compiled$pages[1:2], d, "Arm", continued = "(continued)"), c(7L, 7L))
  # Group A (5 rows) fits a page, so after #v(2cm) on page 3 it moves whole
  # to the next page, where A (5) + B (2) and B (7) fill two pages.
  expect_identical(expect_topic_lines(compiled$pages[-(1:2)], d, "Arm", continued = "(continued)"), c(7L, 7L))
})

test_that("a table gives its marks room from one page width on, and compiles without a word on either side of it", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  # With room for its marks this table is 121.611pt wide. It asks for the
  # room when the page has at least that between its margins of 20pt, and
  # not a fraction of a point less: the widths here go across that in steps
  # of 0.005pt.
  spare <- seq(-0.0475, 0.0525, by = 0.005)
  asked <- logical(length(spare))
  heights <- c("page", "text", "y")
  for (k in seq_along(spare)) {
    page <- sprintf("#set page(width: %.4fpt, height: 6.4cm, margin: 20pt)", 121.611 + 40 + spare[[k]])
    pages <- compile_typst_table(d, "Subject", page = page)
    places <- word_places(pages, drop = "(continued)")
    # The subject's column is 43pt wide for its header and 71pt for its
    # marked values.
    asked[[k]] <- subject_column_width(places) > 57
    # With the room every repeat has its mark, and without it none has.
    expect_identical(
      expect_topic_lines(pages, d, "Subject", continued = if (asked[[k]]) "(continued)" else ""),
      c(7L, 7L, 6L)
    )
    # The rows are at the same heights at every width.
    if (k == 1) {
      first_places <- places
    }
    expect_identical(places[heights], first_places[heights])
  }
  expect_identical(asked, spare >= 0)
})

# A document's rule for the text of the column header's row, by the row's
# number, as a document that sets its headers in another weight or size has
# it.
bold_header_row <- "#show table.cell.where(y: 0): set text(weight: \"bold\")"
small_header_row <- "#show table.cell.where(y: 0): set text(size: 5pt)"

test_that("a rule for the column header's row moves the width a table gives its marks room from as it moves the table's", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  # The column header's cell asks for the room, so the room is measured in
  # the header's weight and size, and the cells under it in their own.
  # * In bold the table with the room is 127.29pt wide, and the subject's
  #   column 40pt without the room and 72pt with it: every repeat has its
  #   mark.
  # * At 5pt it is 88.807pt wide and the column 27pt or 41pt: the room asked
  #   for is that of a mark at 5pt, a mark at the size of the rows' text does
  #   not fit it, and no repeat has one. The header is lower, and a page
  #   holds eight rows.
  documents <- rbind(
    data.frame(rule = bold_header_row, width = 127.29, column = 56, continued = "(continued)", rows = "7 7 6"),
    data.frame(rule = small_header_row, width = 88.807, column = 34, continued = "", rows = "8 8 4")
  )
  # Well short of the room, across the width it is asked from, and well
  # past it.
  spare <- c(-3, seq(-0.045, 0.055, by = 0.01), 3)
  for (k in seq_len(nrow(documents))) {
    asked <- logical(length(spare))
    for (j in seq_along(spare)) {
      page <- c(
        sprintf("#set page(width: %.4fpt, height: 6.4cm, margin: 20pt)", documents$width[[k]] + 40 + spare[[j]]),
        documents$rule[[k]]
      )
      pages <- compile_typst_table(d, "Subject", page = page)
      asked[[j]] <- subject_column_width(word_places(pages)) > documents$column[[k]]
      rows <- expect_topic_lines(pages, d, "Subject", continued = if (asked[[j]]) documents$continued[[k]] else "")
      expect_identical(paste(rows, collapse = " "), documents$rows[[k]])
    }
    expect_identical(asked, spare >= 0)
  }
})

test_that("a rule for a row under the column header, by the row's number, costs a table at most its marks or its width", {
  skip_typst_compile_tests()
  # A note of one letter in the first row and of four words in the others.
  d <- subject_groups(c(10, 10))
  d <- cbind(d[c("Subject", "time")], note = c("n", rep("lorem ipsum dolor sit", 19)), d["id"])
  # The cells of the rows under the column header are measured in the first
  # of those rows, so in what a document sets for that row. With the room
  # for its marks this table is 210.334pt wide, and 252.39pt where the notes
  # are at 13pt; the page has 231.362pt for it, between the two.
  page <- "#set page(width: 271.362pt, height: 6.4cm, margin: 20pt)"
  # * Larger text in the first row: the notes are measured larger than they
  #   are. The table has the room and does not ask for it: it is the table
  #   without a mark.
  first_row <- c(page, "#show table.cell.where(y: 1): set text(size: 13pt)")
  pages <- compile_typst_table(d, "Subject", page = first_row)
  expect_identical(word_places(pages), word_places(compile_typst_table(d, "Subject", page = first_row, topic_continued = NA)))
  # * Larger text in a row further down: its note is measured smaller than
  #   it is. The table asks for room it has not, and Typst narrows its
  #   columns as it does those of any table wider than its place: a note
  #   wraps that does not without the mark, and nothing is refused, lost or
  #   outside the table's place.
  fifth_row <- c(page, "#show table.cell.where(y: 5): set text(size: 13pt)")
  pages <- compile_typst_table(d, "Subject", page = fifth_row)
  expect_identical(unlist(lapply(pages, function(pg) pg$text[pg$text %in% d$id])), d$id)
  expect_lte(max(vapply(pages, function(pg) max(pg$x + pg$width), numeric(1))), 251.362)
  for (pg in pages) {
    expect_no_overlap(pg)
  }
  note <- c("lorem", "ipsum", "dolor", "sit")
  expect_identical(lines_with(compile_typst_table(d, "Subject", page = fifth_row, topic_continued = NA), note), 19L)
  expect_identical(lines_with(pages, note), 20L)
})

test_that("a table is measured from its cells where it can be, and to the width of the whole table measured", {
  skip_typst_compile_tests()
  # A topic column as wide as its marked values.
  expect_table_width(subject_groups(c(10, 10)), "Subject", "121.61pt", from = "cells")
  # A heading line with its mark that is wider than the columns under it,
  # over two topic columns.
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as it was planned")
  expect_table_width(d, c("Part", "Treatment", "Subject"), "213.95pt", from = "cells", topic_layout = c("header", "column", "column"), topic_labels = TRUE)
  # Every topic column in the heading line.
  expect_table_width(d, c("Part", "Treatment", "Subject"), "340.17pt", from = "cells", topic_layout = "header", topic_labels = TRUE)
  # Columns of a fixed width, and a rule after a row-header column.
  d <- subject_groups(c(3, 3))
  expect_table_width(d, "Subject", "172.08pt", from = "cells", widths = c(time = "3cm", id = "20pt"), header_cols = 1)
  # A raw column whose cells set their own inset, which a stack of the
  # column's cells would not have: such a table is measured whole.
  d <- subject_groups(c(3, 3))
  d$time <- "#table.cell(inset: 20pt)[t]"
  expect_table_width(d, "Subject", "135.79pt", from = "whole", raw_cols = "time")
})

test_that("a table with topic columns says which of them are in the heading line and which are columns", {
  skip_typst_compile_tests()
  d <- part_treatment_subject()
  topics <- c("Part", "Treatment", "Subject")
  # Three tables in a document, in the three kinds of layout: each says
  # the layout it was asked for and the form it has, in the document's
  # order. What they say shows nowhere on their own pages.
  mixed <- typst_table_document(d, topics, page = seven_row_page, topic_layout = c("header", "column", "column"))
  in_line <- typst_table_document(d, topics, topic_layout = "header")[-(1:3)]
  columns <- typst_table_document(d, topics)[-(1:3)]
  compiled <- compile_typst_forms(c(mixed, in_line, columns))
  expect_identical(
    compiled$forms,
    rbind(
      data.frame(asked = "header+column+column", heading = "Part", columns = "Treatment+Subject"),
      data.frame(asked = "header+header+header", heading = "Part+Treatment+Subject", columns = ""),
      data.frame(asked = "column+column+column", heading = "", columns = "Part+Treatment+Subject")
    )
  )
  # The pages are those of the document without the question.
  expect_identical(word_places(compiled$pages), word_places(compile_typst(c(mixed, in_line, columns))$pages))
})

test_that("an \"auto\" table that would be refused as columns puts its topic column in the heading line", {
  skip_typst_compile_tests()
  # One topic column with a value of one long word, a column of text and
  # eight columns of one wide character, on a portrait A4 page with the
  # margins and the text size a Quarto document has: counted in characters
  # the table fits, and Typst narrows the topic column to less than its
  # word.
  d <- data.frame(
    Subject = rep("AAAAAAAAAAAAAAz0", 3),
    Parameter = c("Area under the concentration-time curve from time zero to infinity", "Cmax", "Tmax")
  )
  for (name in LETTERS[1:8]) {
    d[[name]] <- "W"
  }
  page <- "#set page(paper: \"a4\", margin: (x: 1.25in, y: 1.25in))"
  as_columns <- compile_typst(typst_table_document(d, "Subject", page = page, size = "11pt"))
  expect_false(as_columns$status == 0L)
  expect_match(as_columns$output[[1]], "topictable: the topic column \"Subject\" is narrower than the longest word of its values")
  auto <- compile_typst_forms(typst_table_document(d, "Subject", page = page, size = "11pt", topic_layout = "auto"))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Subject", columns = ""))
  # It is the table that the "header" layout gives.
  expect_identical(
    word_places(auto$pages),
    word_places(compile_typst_table(d, "Subject", page = page, size = "11pt", topic_layout = "header"))
  )
  # With room for the word the same table keeps its topic column a column.
  roomy <- compile_typst_forms(typst_table_document(d, "Subject", page = "#set page(paper: \"a4\", flipped: true)", size = "11pt", topic_layout = "auto"))
  expect_identical(roomy$forms, data.frame(asked = "auto", heading = "", columns = "Subject"))
})

# A table with three topic columns whose values are long: a part of several
# words, a treatment of two long words, and a subject of one.
long_topics <- function() {
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as planned")
  d$Treatment <- paste("Pharmacokinetically equivalent", d$Treatment)
  d$Subject <- paste0("Subject-AAAAAAAA-", d$Subject)
  d
}

# A table with three topic columns whose outermost value is of many short
# words: it fits a narrow column, in many lines.
wordy_topics <- function() {
  d <- part_treatment_subject()
  d$Part <- paste(d$Part, "of the study as it was planned in the protocol and in all of its amendments")
  d
}

test_that("an \"auto\" table takes the first form it is not refused in, from every topic column a column on", {
  skip_typst_compile_tests()
  topics <- c("Part", "Treatment", "Subject")
  # Short values on a narrow page and on a wide one; values of long words
  # on pages from narrow to wide; a value of many short words, which wraps
  # where its column is narrowed, on a high page and on a low one.
  cases <- rbind(
    data.frame(values = "short", width = c(5.5, 12), height = 14),
    data.frame(values = "long", width = c(5.5, 8, 12, 18), height = 14),
    data.frame(values = "wordy", width = 9, height = c(14, 4.5))
  )
  fixtures <- list(short = part_treatment_subject(), long = long_topics(), wordy = wordy_topics())
  chosen <- integer(nrow(cases))
  reasons <- character(0)
  for (k in seq_len(nrow(cases))) {
    d <- fixtures[[cases$values[[k]]]]
    page <- sprintf("#set page(width: %scm, height: %scm, margin: 0.8cm)", cases$width[[k]], cases$height[[k]])
    auto <- compile_typst_forms(typst_table_document(d, topics, page = page, topic_layout = "auto"))
    expect_identical(auto$forms$asked, "auto")
    form <- lengths(strsplit(auto$forms$heading, "+", fixed = TRUE))
    chosen[[k]] <- form
    expect_identical(c(auto$forms$heading, auto$forms$columns), c(paste(topics[seq_len(3) <= form], collapse = "+"), paste(topics[seq_len(3) > form], collapse = "+")))
    # Every form before it is refused, for a topic column.
    for (before in seq_len(form) - 1L) {
      refused <- compile_typst(typst_table_document(d, topics, page = page, topic_layout = form_layout(before, 3L)))
      expect_false(refused$status == 0L)
      expect_match(refused$output[[1]], "^error: assertion failed: topictable: .*topic column")
      reasons <- c(reasons, if (grepl("is too tall for the page", refused$output[[1]], fixed = TRUE)) "tall" else "narrow")
    }
    # And it is the table that the layout of that form gives.
    expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, topics, page = page, topic_layout = form_layout(form, 3L))))
  }
  # Short values keep their innermost topic column on the narrow page; long
  # words take a topic column fewer with each wider page; the value that
  # wraps is a column on the high page and in the heading line on the low.
  expect_identical(chosen, c(2L, 0L, 3L, 2L, 1L, 0L, 0L, 1L))
  # The forms passed over were refused for both reasons.
  expect_identical(sort(unique(reasons)), c("narrow", "tall"))
})

test_that("an \"auto\" table passes over a form whose tallest heading line and tallest value do not fit a page together", {
  skip_typst_compile_tests()
  # The first part has a name of three lines in the heading line, over a
  # treatment of one line; the second a name of one line, over a treatment
  # of five lines in its column. The page has 95pt between its margins.
  lorem <- c("lorem", "ipsum", "dolor", "sit", "amet")
  d <- data.frame(
    Part = rep(c(paste(c("P1", rep(lorem, length.out = 26)), collapse = " "), "P2"), each = 2),
    Treatment = rep(c("T1", paste(c("T2", rep(lorem, length.out = 34)), collapse = " ")), each = 2),
    Subject = sprintf("S%d", 1:4),
    time = sprintf("t%d", 1:4),
    id = sprintf("r%03d", 1:4)
  )
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 345pt, height: 140pt, margin: 22.5pt)"
  # With every topic column a column the table is refused: a part's name is
  # too tall in its column.
  expect_match(refusal_message(compile_typst(typst_table_document(d, topics, page = page, topic_layout = "column"))), "is too tall for the page", fixed = TRUE)
  # With the part in the heading line it is laid out when that is asked
  # for: each group's own line and value fit a page (T2 spans both rows of
  # P2, so both fit on page 2).
  expect_identical(length(compile_typst_table(d, topics, page = page, topic_layout = form_layout(1L, 3L))), 2L)
  # "auto" tries that form with the first part's line and the second part's
  # treatment together, which no page holds, and takes the next one: the
  # treatment in the heading line too. It is that form's table.
  auto <- compile_typst_forms(typst_table_document(d, topics, page = page, topic_layout = "auto"))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Part+Treatment", columns = "Subject"))
  expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, topics, page = page, topic_layout = form_layout(2L, 3L))))
  expect_identical(unlist(lapply(auto$pages, function(pg) pg$text[pg$text %in% d$id])), d$id)
})

test_that("an \"auto\" table has its marks, its labels and its widths in the form it takes", {
  skip_typst_compile_tests()
  # With room, on a page of seven rows: every topic column a column, and a
  # mark on every repeat.
  d <- subject_groups(c(10, 10))
  roomy <- compile_typst_forms(typst_table_document(d, "Subject", page = seven_row_page, topic_layout = "auto"))
  expect_identical(roomy$forms, data.frame(asked = "auto", heading = "", columns = "Subject"))
  expect_identical(expect_topic_lines(roomy$pages, d, "Subject", continued = "(continued)"), c(7L, 7L, 6L))
  # Too narrow for the part as a column: the part in the heading line, and
  # the table that the layout of that form gives, with the same arguments:
  # the line names its column, another mark, a width that is a share of the
  # table's.
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 12cm, height: 8cm, margin: 0.8cm)"
  settings <- list(
    list(topic_labels = TRUE),
    list(topic_continued = "(cont.)"),
    list(topic_continued = NA),
    list(widths = c(time = "1fr", id = "15%"))
  )
  for (setting in settings) {
    d <- long_topics()
    auto <- compile_typst_forms(do.call(typst_table_document, c(list(d, topics, page = page, topic_layout = "auto"), setting)))
    expect_identical(auto$forms, data.frame(asked = "auto", heading = "Part", columns = "Treatment+Subject"))
    forced <- do.call(compile_typst_table, c(list(d, topics, page = page, topic_layout = c("header", "column", "column")), setting))
    expect_identical(word_places(auto$pages), word_places(forced))
    # What the setting is for is on the pages.
    said <- word_places(auto$pages)$text
    expect_identical("Part:" %in% said, identical(names(setting), "topic_labels"))
    expect_identical("(cont.)" %in% said, identical(setting[[1]], "(cont.)"))
    expect_identical("(continued)" %in% said, !identical(names(setting), "topic_continued"))
  }
})

test_that("each \"auto\" table of a document finds its own form, also in the columns of a page", {
  skip_typst_compile_tests()
  # On a page of two columns, each 6cm wide: a table of short values keeps
  # its topic columns, and the one after it, of long values, keeps one.
  short <- part_treatment_subject()
  long <- long_topics()
  long$id <- sub("r", "q", long$id, fixed = TRUE)
  topics <- c("Part", "Treatment", "Subject")
  page <- "#set page(width: 14cm, height: 9cm, margin: 0.8cm, columns: 2)"
  compiled <- compile_typst_forms(c(
    typst_table_document(short, topics, page = page, topic_layout = "auto"),
    typst_table_document(long, topics, topic_layout = "auto")[-(1:3)]
  ))
  expect_identical(
    compiled$forms,
    rbind(
      data.frame(asked = "auto", heading = "", columns = "Part+Treatment+Subject"),
      data.frame(asked = "auto", heading = "Part+Treatment", columns = "Subject")
    )
  )
  # It is the document of the two tables in the layouts of those forms.
  forced <- compile_typst(c(
    typst_table_document(short, topics, page = page, topic_layout = "column"),
    typst_table_document(long, topics, topic_layout = c("header", "header", "column"))[-(1:3)]
  ))
  expect_silent_typst_compile(forced)
  expect_identical(word_places(compiled$pages), word_places(forced$pages))
})

test_that("an \"auto\" table whose cells cannot be read one by one puts every topic column in the heading line", {
  skip_typst_compile_tests()
  # A raw column whose cells are table cells of their own, on a page with
  # room for the topic column: the form is not looked for, and the table
  # takes the one that is never refused.
  d <- subject_groups(c(3, 3))
  d$time <- "#table.cell(inset: 8pt)[t]"
  page <- "#set page(width: 14cm, height: 12cm, margin: 0.8cm)"
  auto <- compile_typst_forms(typst_table_document(d, "Subject", page = page, topic_layout = "auto", raw_cols = "time"))
  expect_identical(auto$forms, data.frame(asked = "auto", heading = "Subject", columns = ""))
  expect_identical(word_places(auto$pages), word_places(compile_typst_table(d, "Subject", page = page, topic_layout = "header", raw_cols = "time")))
  # The same table with the column as text finds its form: a column.
  expect_identical(
    compile_typst_forms(typst_table_document(d, "Subject", page = page, topic_layout = "auto"))$forms,
    data.frame(asked = "auto", heading = "", columns = "Subject")
  )
})

test_that("a table measured from its cells has its column header in the header's row, and the other cells under it", {
  skip_typst_compile_tests()
  # A document's rule for the column header's row is a rule for the header
  # and for the room its cells ask for, and not for the cells of the rows
  # under it: the table measured from its cells is as wide as the whole
  # table measured, with a topic column (121.61pt without a rule) and with
  # a heading line over two topic columns (195.9pt without one).
  page <- "#set page(width: 14cm, height: 8cm, margin: 0.8cm)"
  d <- subject_groups(c(10, 10))
  expect_table_width(d, "Subject", "127.29pt", from = "cells", page = c(page, bold_header_row))
  expect_table_width(d, "Subject", "88.81pt", from = "cells", page = c(page, small_header_row))
  d <- part_treatment_subject()
  topics <- c("Part", "Treatment", "Subject")
  expect_table_width(d, topics, "195.9pt", from = "cells", topic_layout = c("header", "column", "column"), topic_labels = TRUE)
  expect_table_width(d, topics, "208.31pt", from = "cells", page = c(page, bold_header_row), topic_layout = c("header", "column", "column"), topic_labels = TRUE)
  expect_table_width(d, topics, "133.68pt", from = "cells", page = c(page, small_header_row), topic_layout = c("header", "column", "column"), topic_labels = TRUE)
})

test_that("a rule for the column header's row that widens its text does not make a topic column's words refused", {
  skip_typst_compile_tests()
  # A topic column's values show in the body, and their words are checked
  # as the body shows them, by the check and by the "auto" probe alike; a
  # rule for the header's row does not apply to them.
  d <- data.frame(T1 = sprintf("L1%s%d", strrep("v", 6), (0:11) %/% 4))
  for (j in 1:5) d[[sprintf("Concentration%d", j)]] <- (1:12) %% 7 + j
  d$id <- sprintf("r%02d", 1:12)
  rules <- c(
    "#show table.cell.where(y: 0): strong",
    "#show table.cell.where(y: 0): set text(weight: \"bold\")",
    "#show table.cell.where(y: 0): set text(size: 14pt)",
    "#show table.cell.where(y: 0): set text(weight: \"bold\", size: 16pt)"
  )
  for (rule in rules) {
    for (width in c(5.5, 6.5, 7.5, 8.5, 10)) {
      page <- c(sprintf("#set page(width: %sin, height: 11in, margin: 1.25in)", width), rule, "#set text(size: 11pt)")
      # The "auto" table is never refused, and is the table its form gives.
      found <- compile_typst_forms(c(page, typst_table_source(d, "T1", topic_layout = "auto")))
      form <- if (found$forms$heading == "T1") 1L else 0L
      alone <- compile_typst(c(page, typst_table_source(d, "T1", topic_layout = form_layout(form, 1L))))
      expect_silent_typst_compile(alone)
      expect_identical(word_places(found$pages), word_places(alone$pages))
    }
  }
  # A "column" table whose values fit their column is not refused under a
  # rule that makes the header's text wider than the values.
  wide_header <- d[c("T1", "Concentration1", "id")]
  expect_silent_typst_compile(compile_typst(c(
    "#set page(width: 4.5in, height: 6in, margin: 0.5in)", "#show table.cell.where(y: 0): set text(size: 20pt)",
    "#set text(size: 11pt)", typst_table_source(wide_header, "T1")
  )))
})

test_that("stated limit: a rule for the first body row by its number is the style a topic column's words are checked in", {
  skip_typst_compile_tests()
  # Pins the limit stated in ?topic_table: the words of a topic
  # column are measured as the first row under the column header shows
  # them, so a rule that makes that row's text wider refuses a "column"
  # table whose values fit the body's text. A change here is a change of
  # the stated limit.
  d <- data.frame(T1 = sprintf("L1%s%d", strrep("v", 6), (0:11) %/% 4))
  for (j in 1:5) d[[sprintf("Concentration%d", j)]] <- (1:12) %% 7 + j
  d$id <- sprintf("r%02d", 1:12)
  page <- c("#set page(width: 8.5in, height: 11in, margin: 1.25in)", "#set text(size: 11pt)")
  expect_silent_typst_compile(compile_typst(c(page, typst_table_source(d, "T1"))))
  refused <- compile_typst(c(page, "#show table.cell.where(y: 1): set text(size: 14pt, weight: \"bold\")", typst_table_source(d, "T1")))
  expect_true(refused$status != 0L)
  expect_match(paste(refused$output, collapse = " "), "the topic column \"T1\" is narrower than the longest word of its values", fixed = TRUE)
})

test_that("a topic column compiles when table.inset is a function or an array", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  cases <- list(
    list(rule = "#set table(inset: (x, y) => if y == 0 { 6pt } else { 4pt })", rows = c(8L, 8L, 4L)),
    list(rule = "#set table(inset: ((x: 4pt, y: 3pt), (x: 6pt, y: 3pt)))", rows = c(10L, 10L))
  )
  for (case in cases) {
    page <- c(seven_row_page, case$rule)
    pages <- compile_typst_table(d, "Subject", page = page)
    rows <- expect_topic_lines(pages, d, "Subject", continued = "(continued)")
    expect_identical(rows, case$rows)
  }
})

test_that("a topic column compiles when table.inset is a dictionary without bottom", {
  skip_typst_compile_tests()
  d <- subject_groups(c(10, 10))
  cases <- list(
    list(rule = "#set table(inset: (y: 6pt))", rows = c(6L, 6L, 6L, 2L)),
    list(rule = "#set table(inset: (rest: 5pt))", rows = c(7L, 7L, 6L))
  )
  for (case in cases) {
    page <- c(seven_row_page, case$rule)
    pages <- compile_typst_table(d, "Subject", page = page)
    rows <- expect_topic_lines(pages, d, "Subject", continued = "(continued)")
    expect_identical(rows, case$rows)
  }
})

test_that("escaped leading colons and carets render literally in Typst", {
  skip_typst_compile_tests()
  texts <- c(":::", "::: note", ": Foo", "Area (m^2^)")
  d <- data.frame(id = sprintf("r%02d", seq_along(texts)), value = texts)
  page <- compile_typst_table(d, page = "#set page(width: 16cm, height: auto, margin: 0.8cm)")[[1]]
  shown <- vapply(d$id, function(id) line_text(page, page$y[page$text == id], drop = id), character(1))
  expect_identical(unname(shown), texts)
})

test_that("a justified repeated heading line does not paint its continuation mark over its text", {
  skip_typst_compile_tests()
  d <- data.frame(
    Topic = rep("hotel hotel alpha hotel papa golf india hotel", 14),
    a = sprintf("a%02d", 1:14),
    b = sprintf("b%02d", 1:14),
    id = sprintf("r%02d", 1:14)
  )
  page <- c("#set page(width: 7cm, height: 6.4cm, margin: 0.8cm)", "#set par(justify: true)")
  pages <- compile_typst_table(d, "Topic", page = page, size = "8pt", topic_layout = "header")
  expect_identical(length(pages), 3L)
  expect_identical(unlist(lapply(pages, function(pg) pg$text[pg$text %in% d$id])), d$id)
  expect_true("(continued)" %in% pages[[2]]$text)
  for (pg in pages) {
    expect_no_overlap(pg)
  }
})

test_that("a topic value repeats at the top of each page column when each row fills its column", {
  skip_typst_compile_tests()
  d <- data.frame(
    Topic = rep("end", 4),
    note = rep(paste(rep("word", 20), collapse = " "), 4),
    id = sprintf("r%d", 1:4)
  )
  page <- "#set page(width: 14cm, height: 7cm, margin: 0.6cm, columns: 2)"
  pages <- compile_typst_table(d, "Topic", page = page, topic_layout = "column", widths = c(note = "2.3cm", id = "0.8cm"))
  expect_identical(length(pages), 2L)
  mid <- 7 / 2.54 * 72
  # Page 1 has rows 1 and 2 at the same y, one in each page column.
  expect_identical(pages[[1]]$y[pages[[1]]$text == "r1"], pages[[1]]$y[pages[[1]]$text == "r2"])
  expect_lt(pages[[1]]$x[pages[[1]]$text == "r1"], mid)
  expect_gt(pages[[1]]$x[pages[[1]]$text == "r2"], mid)
  # Every page column shows the topic value; columns 2, 3, and 4 show the repeat mark.
  for (p in seq_along(pages)) {
    pg <- pages[[p]]
    expect_no_overlap(pg)
    ends <- pg[pg$text == "end", ]
    expect_identical(nrow(ends), 2L)
    expect_identical(c(sum(ends$x < mid), sum(ends$x > mid)), c(1L, 1L))
  }
  marks1 <- pages[[1]][pages[[1]]$text == "(continued)", ]
  expect_identical(nrow(marks1), 1L)
  expect_gt(marks1$x, mid)
  marks2 <- pages[[2]][pages[[2]]$text == "(continued)", ]
  expect_identical(nrow(marks2), 2L)
  expect_identical(c(sum(marks2$x < mid), sum(marks2$x > mid)), c(1L, 1L))
})

test_that("a blank topic value of a no-break or zero-width space shows no lone continuation mark", {
  skip_typst_compile_tests()
  for (blank in c("\u00a0", "\u200b")) {
    d <- data.frame(
      "Participant Identifier Number" = rep(blank, 14),
      time = sprintf("t%d", 1:14),
      id = sprintf("r%02d", 1:14),
      check.names = FALSE
    )
    pages <- compile_typst_table(d, "Participant Identifier Number", page = seven_row_page)
    expect_identical(length(pages), 2L)
    expect_false("(continued)" %in% word_places(pages)$text)
  }
})

test_that("topic_rules compiles and places horizontal rules at each topic group change", {
  skip_typst_compile_tests()
  d <- data.frame(
    part = rep(c("P1", "P2"), times = c(6, 4)),
    subject = rep(c("S1", "S2", "S1", "S2"), times = c(3, 3, 2, 2)),
    time = sprintf("t%d", sequence(c(3, 3, 2, 2))),
    id = sprintf("r%02d", 1:10)
  )
  pages_col <- compile_typst_table(
    d, c("part", "subject"),
    page = seven_row_page, topic_layout = "column", topic_rule = TRUE
  )
  expect_identical(
    sum(expect_topic_lines(pages_col, d, c("part", "subject"), continued = "(continued)")),
    10L
  )
  expect_identical(vapply(pages_col, function(page) sum(page$text %in% d$id), integer(1)), c(6L, 4L))

  pages_mix <- compile_typst_table(
    d, c("part", "subject"),
    page = seven_row_page, topic_layout = c("header", "column"), topic_rule = TRUE
  )
  expect_identical(
    sum(expect_topic_lines(pages_mix, d, c("part", "subject"), continued = "(continued)", heading = 1L)),
    10L
  )
  expect_identical(vapply(pages_mix, function(page) sum(page$text %in% d$id), integer(1)), c(6L, 4L))

  pages_auto <- compile_typst_table(
    d, c("part", "subject"),
    page = seven_row_page, topic_layout = "auto", topic_rule = TRUE
  )
  expect_identical(
    sum(expect_topic_lines(pages_auto, d, c("part", "subject"), continued = "(continued)")),
    10L
  )

  # Pin the count, start columns, and placement before level-2 headers of the
  # top-level table.hline() children produced by topictable-topic-table()
  # (3 group changes after row 1 plus the closing table.hline() = 4 when on;
  # 1 closing rule when off).
  cases <- list(
    list(layout = "column", form = 0L, rules = FALSE, count = "1", starts = "0", ys = "auto", before = "0"),
    list(layout = "column", form = 0L, rules = TRUE, count = "4", starts = "1,0,1,0", ys = "4,7,9,auto", before = "0"),
    list(layout = c("header", "column"), form = 1L, rules = FALSE, count = "1", starts = "0", ys = "auto", before = "0"),
    list(layout = c("header", "column"), form = 1L, rules = TRUE, count = "4", starts = "0,0,0,0", ys = "5,8,11,auto", before = "1")
  )
  for (cs in cases) {
    doc <- c(
      "#set page(width: 14cm, height: 8cm, margin: 0.8cm)",
      "#set text(size: 9pt)",
      typst_table_source(d, c("part", "subject"), topic_layout = cs$layout, topic_rule = cs$rules),
      "#pagebreak()",
      "#{",
      sprintf(
        "  let whole = topictable-topic-table(%d, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain)",
        cs$form
      ),
      "  let rules = whole.children.filter(c => c.func() == table.hline)",
      "  let starts = rules.map(c => str(c.at(\"start\", default: 0))).join(\",\")",
      "  let ys = rules.map(c => repr(c.at(\"y\", default: auto))).join(\",\")",
      "  let n = whole.children.len()",
      "  let before = range(n - 1).filter(i => whole.children.at(i).func() == table.hline and whole.children.at(i + 1).func() == table.header).len()",
      "  [RULES=#rules.len() STARTS=#starts YS=#ys BEFORE=#before]",
      "}"
    )
    compiled <- compile_typst(doc)
    expect_silent_typst_compile(compiled)
    said <- compiled$pages[[length(compiled$pages)]]$text
    expect_true(paste0("RULES=", cs$count) %in% said)
    expect_true(paste0("STARTS=", cs$starts) %in% said)
    expect_true(paste0("YS=", cs$ys) %in% said)
    expect_true(paste0("BEFORE=", cs$before) %in% said)
  }
})

# The horizontal rules drawn on a document's first page, from its PDF
# rendered at 72 dpi (one pixel a point): each pixel row with more than 100
# dark pixels, which no line of text has, with where its dark pixels start
# and end.
#
# @param lines Typst source lines of the document.
# @returns A data frame with one row per rule: `y`, `x0` and `x1`, in points.
drawn_rules <- function(lines) {
  dir <- tempfile("topictable-typst-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  typ <- file.path(dir, "fixture.typ")
  pdf <- file.path(dir, "fixture.pdf")
  writeLines(enc2utf8(lines), typ, useBytes = TRUE)
  compiled <- run_typst_compile(typ, pdf)
  expect_identical(compiled$status, 0L)
  # The bitmap is raw bytes, channel by x by y; its first channel as
  # integers, x by y.
  bitmap <- pdftools::pdf_render_page(pdf, dpi = 72)
  img <- array(as.integer(bitmap[1, , ]), dim(bitmap)[2:3])
  rows <- which(colSums(img < 220) > 100)
  if (length(rows) == 0L) {
    return(data.frame(y = integer(0), x0 = integer(0), x1 = integer(0)))
  }
  groups <- split(rows, cumsum(c(1L, diff(rows) > 1L)))
  y <- vapply(groups, function(grp) {
    if (length(grp) == 1L) grp else grp[[which.min(colMeans(img[, grp, drop = FALSE]))]]
  }, integer(1), USE.NAMES = FALSE)
  x0 <- vapply(y, function(row) {
    thr <- if (min(img[, row]) < 64) 128 else 220
    min(which(img[, row] < thr))
  }, integer(1))
  x1 <- vapply(y, function(row) {
    thr <- if (min(img[, row]) < 64) 128 else 220
    max(which(img[, row] < thr))
  }, integer(1))
  data.frame(y = y, x0 = x0, x1 = x1)
}

test_that("topic_rules draws a rule where each group ends, from the column of the topic that changes", {
  skip_typst_compile_tests()
  d <- data.frame(
    part = rep(c("P1", "P2"), times = c(6, 4)),
    subject = rep(c("S1", "S2", "S1", "S2"), times = c(3, 3, 2, 2)),
    time = sprintf("t%d", sequence(c(3, 3, 2, 2))),
    id = sprintf("r%02d", 1:10)
  )
  # Without cell strokes, a rule drawn is the top frame rule, the header rule,
  # the bottom frame rule, or a topic rule. The table runs from x = 23pt to
  # 200pt and the subject's column starts at 87pt; rows 3, 6 and 8 end
  # groups, at y = 87pt, 135pt and 166pt. A topic rule is 0.5pt, drawn
  # across two pixel rows; the helper reports the darker, row 167 for the
  # last one.
  page <- c("#set page(width: 14cm, height: 8cm, margin: 0.8cm)", "#set text(size: 9pt)", "#set table(stroke: none)")
  without <- c(page, typst_table_source(d, c("part", "subject"), topic_layout = "column", topic_rule = FALSE))
  with <- c(page, typst_table_source(d, c("part", "subject"), topic_layout = "column", topic_rule = TRUE))
  expect_identical(drawn_rules(without), data.frame(y = c(23L, 39L, 198L), x0 = 23L, x1 = 200L))
  # A subject's group ends under the subject's column only; the part's group
  # ends across the whole table.
  expect_identical(
    drawn_rules(with),
    data.frame(y = c(23L, 39L, 87L, 135L, 167L, 198L), x0 = c(23L, 23L, 87L, 23L, 87L, 23L), x1 = 200L)
  )
})

test_that("a long wrapped topic value spans its group's short rows instead of stretching the first row", {
  skip_typst_compile_tests()
  val1 <- "Group one with a long label that wraps across several lines in a narrow column"
  val2 <- "Group two with another long label that also wraps across several lines here"
  d <- data.frame(
    Topic = rep(c(val1, val2), each = 5),
    time = sprintf("t%d", rep(1:5, 2)),
    id = sprintf("r%02d", 1:10)
  )
  # Same long values forced into one-row groups (distinct single-row labels
  # keep all topic groups contiguous while preventing any span over rows 2-5).
  d_forced <- d
  d_forced$Topic <- c(val1, "a", "b", "c", "d", val2, "e", "f", "g", "h")
  page <- "#set page(width: 9cm, height: auto, margin: 0.8cm)"
  w <- c(time = "1.5cm", id = "1.5cm")
  spanned <- compile_typst_table(d, "Topic", page = page, widths = w, topic_continued = NA)
  forced <- compile_typst_table(d_forced, "Topic", page = page, widths = w, topic_continued = NA)
  expect_identical(length(spanned), 1L)
  expect_identical(length(forced), 1L)
  expect_topic_column_words(spanned, d, "Topic", continued = "")
  pg <- spanned[[1]]
  pg_forced <- forced[[1]]
  # Spanned, the table ends at 194pt and its rows are 16pt apart; forced
  # into one row, the long value stretches that row to 39pt and the table
  # ends at 241pt.
  expect_equal(max(pg$y + pg$height), 194)
  expect_equal(max(pg_forced$y + pg_forced$height), 241)
  expect_equal(pg$y[pg$text == "r02"] - pg$y[pg$text == "r01"], 16)
  expect_equal(pg_forced$y[pg_forced$text == "r02"] - pg_forced$y[pg_forced$text == "r01"], 39)
  # Wrapped lines of group 1's topic value extend down beside row 2 and below.
  header_y <- min(pg$y)
  time_x <- pg$x[pg$y == header_y & pg$text == "time"]
  g1_y1 <- pg$y[pg$text == "r01"]
  g1_y2 <- pg$y[pg$text == "r02"]
  g1_y5 <- pg$y[pg$text == "r05"]
  g1_topic <- pg[pg$y >= g1_y1 - 1 & pg$y <= g1_y5 + 1 & pg$x < time_x - 1, ]
  # Three lines, the last below row 2 (at 57pt).
  expect_equal(unique(g1_topic$y), c(41, 53, 64))
  expect_equal(g1_y2, 57)
})

test_that("a wrapped topic group that crosses a page break repeats on the second page with the continuation mark", {
  skip_typst_compile_tests()
  d <- data.frame(
    Topic = rep(c(
      "Group one with a long wrapped topic label A",
      "Group two with a long wrapped topic label B"
    ), each = 10),
    time = sprintf("t%d", rep(1:10, 2)),
    id = sprintf("r%02d", 1:20)
  )
  page <- "#set page(width: 10cm, height: 6.4cm, margin: 0.8cm)"
  w <- c(time = "1.5cm", id = "1.5cm")
  pages <- compile_typst_table(d, "Topic", page = page, widths = w)
  expect_identical(length(pages), 3L)
  expect_identical(expect_topic_column_words(pages, d, "Topic", continued = "(continued)"), c(7L, 7L, 6L))
  expect_false("(continued)" %in% pages[[1]]$text)
  expect_identical(count_word(pages[[2]], "(continued)"), 1L)
  expect_identical(count_word(pages[[3]], "(continued)"), 1L)
  # Confirm the topic value actually wrapped onto multiple lines.
  pg1 <- pages[[1]]
  time_x <- pg1$x[pg1$y == min(pg1$y) & pg1$text == "time"]
  topic1 <- pg1[pg1$y > min(pg1$y) & pg1$x < time_x - 1, ]
  expect_identical(length(unique(topic1$y)), 2L)
})

test_that("a multi-page table with long wrapped values in two topic columns compiles without a convergence warning", {
  skip_typst_compile_tests()
  d <- data.frame(
    Part = rep(c(
      "Part one long study arm label wrapping",
      "Part two long study arm label wrapping"
    ), each = 20),
    Subject = rep(sprintf("Subject %02d long wrapped label text", 1:4), each = 10),
    time = sprintf("t%d", rep(1:10, 4)),
    id = sprintf("r%02d", 1:40)
  )
  page <- "#set page(width: 13cm, height: 7.1cm, margin: 0.8cm)"
  w <- c(time = "1.4cm", id = "1.4cm")
  # compile_typst_table() fails on any compiler warning (including "layout did not converge").
  pages_marked <- compile_typst_table(d, c("Part", "Subject"), page = page, widths = w)
  expect_identical(vapply(pages_marked, function(page) sum(page$text %in% d$id), integer(1)), rep(8L, 5))
  expect_identical(unlist(lapply(pages_marked, function(pg) pg$text[pg$text %in% d$id])), d$id)
  for (pg in pages_marked) {
    expect_no_overlap(pg)
  }
  pages_plain <- compile_typst_table(d, c("Part", "Subject"), page = page, widths = w, topic_continued = NA)
  expect_identical(length(pages_plain), 5L)
  expect_topic_column_words(pages_plain, d, c("Part", "Subject"), continued = "")
  # Confirm both topic columns actually wrapped onto multiple lines.
  pg1 <- pages_plain[[1]]
  header_y <- min(pg1$y)
  subj_x <- pg1$x[pg1$y == header_y & pg1$text == "Subject"]
  time_x <- pg1$x[pg1$y == header_y & pg1$text == "time"]
  part_words <- pg1[pg1$y > header_y & pg1$x < subj_x - 1, ]
  subj_words <- pg1[pg1$y > header_y & pg1$x >= subj_x - 1 & pg1$x < time_x - 1, ]
  expect_identical(length(unique(part_words$y)), 2L)
  expect_identical(length(unique(subj_words$y)), 2L)
})

test_that("an inner group that fits on a page is never split, and turning off topic_keep allows splitting", {
  skip_typst_compile_tests()
  d <- subject_groups(c(5, 4, 5))
  pages <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, "Subject", continued = "(continued)"), c(5L, 4L, 5L))
  expect_false("(continued)" %in% word_places(pages)$text)
  tt_off <- topic_table(d, "Subject", topic_keep_groups = FALSE)
  pages_off <- compile_typst_table(tt_off, page = seven_row_page)
  expect_identical(expect_topic_lines(pages_off, d, "Subject", continued = "(continued)"), c(7L, 7L))
  expect_identical(first_row_line(pages_off[[2]]), c("S02", "(continued)", "t3", "r008"))
})

test_that("an outer group that fits on a page is kept together on one page", {
  skip_typst_compile_tests()
  # P1 (4 rows), P2 (5 rows: S1 of 3 + S2 of 2), P3 (4 rows) on a 7-row page.
  # Although P2/S1 alone would fit in the 3 rows remaining on page 1, P2
  # itself fits a page so all 5 rows of P2 move together to page 2.
  sizes <- c(2, 2, 3, 2, 2, 2)
  d <- data.frame(
    Part = rep(c("P1", "P2", "P3"), times = c(4, 5, 4)),
    Subject = rep(c("S1", "S2", "S1", "S2", "S1", "S2"), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(sum(sizes)))
  )
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)"), c(4L, 5L, 4L))
  expect_false("(continued)" %in% word_places(pages)$text)
})

test_that("an outer group longer than a page breaks only between fitting inner groups and repeats marked on the next page", {
  skip_typst_compile_tests()
  # P1 has 12 rows (four 3-row subjects) > 7; P2 has 6 rows (two 3-row
  # subjects) <= 7. P1 breaks cleanly between S2 and S3, repeating marked on
  # page 2, while P2 moves whole to page 3.
  d <- data.frame(
    Part = rep(c("P1", "P2"), times = c(12, 6)),
    Subject = rep(c("S1", "S2", "S3", "S4", "S1", "S2"), each = 3),
    time = sprintf("t%d", rep(1:3, 6)),
    id = sprintf("r%03d", 1:18)
  )
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)"), c(6L, 6L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("P1", "(continued)", "S3", "t1", "r007"))
  expect_identical(first_row_line(pages[[3]]), c("P2", "S1", "t1", "r013"))
})

test_that("an inner group longer than a page breaks across pages and repeats with its outer group", {
  skip_typst_compile_tests()
  # P1/S1 (4 rows) fits; P1/S2 (10 rows) is longer than a 7-row page so it
  # breaks across pages 1 and 2 and repeats with P1 on page 2; P2/S1 (4 rows)
  # moves whole to page 3.
  sizes <- c(4, 10, 4)
  d <- data.frame(
    Part = rep(c("P1", "P2"), times = c(14, 4)),
    Subject = rep(c("S1", "S2", "S1"), times = sizes),
    time = sprintf("t%d", sequence(sizes)),
    id = sprintf("r%03d", seq_len(sum(sizes)))
  )
  pages <- compile_typst_table(d, c("Part", "Subject"), page = seven_row_page)
  expect_identical(expect_topic_lines(pages, d, c("Part", "Subject"), continued = "(continued)"), c(7L, 7L, 4L))
  expect_identical(first_row_line(pages[[2]]), c("P1", "(continued)", "S2", "(continued)", "t4", "r008"))
  expect_identical(first_row_line(pages[[3]]), c("P2", "S1", "t1", "r015"))
})

test_that("a multi-page table of breakable groups with wrapped values taller than a short tail converges without a warning", {
  skip_typst_compile_tests()
  # Six 6-row groups on a 5-row page (room ~86pt): each group's 3-line wrapped
  # value (~41pt) is taller than 2 rows (~32pt) and shorter than 3 rows (~48pt).
  # Without an unbreakable closing tail-span, each group would leave a 1-row
  # tail that expands across passes and cascades past Typst's 5-pass limit.
  # With unbreakable 3-row head- and tail-spans, every group splits 3 + 3
  # across 12 pages and converges silently.
  vals <- sprintf("G%d aaaaaaaaaaaa bbbbbbbbbbbb cccccccccccc", 1:6)
  d <- data.frame(T1 = rep(vals, each = 6), x = sprintf("x%d", 1:36), id = sprintf("r%03d", 1:36))
  w <- c(x = "1.2cm", id = "1.2cm")
  page <- "#set page(width: 7cm, height: 5.2cm, margin: 0.8cm)"
  pages <- compile_typst_table(d, "T1", page = page, widths = w, topic_continued = NA)
  expect_identical(
    expect_topic_column_words(pages, d, "T1", continued = "", bottom = 5.2 / 2.54 * 72 - 22.6),
    rep(3L, 12)
  )
  pages_marked <- compile_typst_table(d, "T1", page = page, widths = w)
  expect_identical(word_places(pages_marked, drop = "(continued)"), word_places(pages))
})

test_that("a captioned figure before a table that is not in it takes no room from the table's first group", {
  skip_typst_compile_tests()
  # The same table after another table's captioned figure, and after a block
  # as tall as that figure (measured, so not placed in the document), at page
  # heights across those where the first group fits beside the figure or
  # not: every row is in the same place after either.
  d <- subject_groups(c(5, 5, 5))
  other <- "figure(rect(height: 20pt), caption: figure.caption(position: top, [Otherword]))"
  for (height in seq(5, 8, by = 0.25)) {
    page <- sprintf("#set page(width: 14cm, height: %scm, margin: 0.8cm)", height)
    after_figure <- c(page, "#set text(size: 9pt)", .typst_figure_rules(), paste0("#", other), typst_table_source(d, "Subject"))
    after_block <- c(
      page, "#set text(size: 9pt)", .typst_figure_rules(),
      sprintf("#context block(height: measure(%s).height)", other),
      typst_table_source(d, "Subject")
    )
    expect_identical(row_places(after_figure, d$id), row_places(after_block, d$id))
  }
})

test_that("a first group that fits a fresh page but not with a sticky caption above it breaks under the caption without orphaning it", {
  skip_typst_compile_tests()
  # Seven rows fill seven_row_page without a caption, so S01 stays whole when
  # uncaptioned; with a sticky top caption above the table, caption + header +
  # 7 rows exceeds the page, so S01 breaks under the caption on page 1 rather
  # than leaving the caption alone on page 1.
  d <- subject_groups(c(7, 3))
  plain <- compile_typst_table(d, "Subject", page = seven_row_page)
  expect_identical(expect_topic_lines(plain, d, "Subject", continued = "(continued)"), c(7L, 3L))
  expect_false("(continued)" %in% word_places(plain)$text)
  compiled <- compile_typst(c(
    seven_row_page,
    "#set text(size: 9pt)",
    .typst_figure_rules(),
    "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: figure.caption(position: top, [Capword]), [",
    typst_table_source(d, "Subject"),
    "])"
  ))
  expect_silent_typst_compile(compiled)
  expect_identical(length(compiled$pages), 2L)
  expect_identical(word_pages(compiled$pages, "Capword"), 1L)
  expect_identical(word_pages(compiled$pages, "r001"), 1L)
  expect_identical(
    expect_topic_lines(table_parts(compiled$pages, "Subject", character(0)), d, "Subject", continued = "(continued)"),
    c(6L, 4L)
  )
  expect_identical(first_row_line(compiled$pages[[2]]), c("S01", "(continued)", "t7", "r007"))
})

test_that("the default top rule is drawn above the column header and suppressed when frame_top is FALSE", {
  skip_typst_compile_tests()
  d <- data.frame(
    part = rep(c("P1", "P2"), times = c(6, 4)),
    subject = rep(c("S1", "S2", "S1", "S2"), times = c(3, 3, 2, 2)),
    time = sprintf("t%d", sequence(c(3, 3, 2, 2))),
    id = sprintf("r%02d", 1:10)
  )
  page <- c("#set page(width: 14cm, height: 8cm, margin: 0.8cm)", "#set text(size: 9pt)", "#set table(stroke: none)")

  # Default emits the top frame rule, the header rule, and the bottom frame rule.
  def_rules <- drawn_rules(c(page, typst_table_source(d, c("part", "subject"))))
  expect_identical(def_rules, data.frame(y = c(23L, 39L, 198L), x0 = 23L, x1 = 200L))

  # Plain tables emit the same three booktabs rules by default, and suppress
  # the cell grid even without a document-level `#set table(stroke: none)`.
  plain_page <- c("#set page(width: 14cm, height: 8cm, margin: 0.8cm)", "#set text(size: 9pt)")
  expect_identical(
    drawn_rules(c(plain_page, typst_table_source(d))),
    drawn_rules(c(page, typst_table_source(d)))
  )
  expect_identical(nrow(drawn_rules(c(page, typst_table_source(d)))), 3L)

  # Turning off frame_top removes only the rule above the column header.
  no_top <- drawn_rules(c(page, typst_table_source(d, c("part", "subject"), frame_top = FALSE)))
  expect_identical(no_top, data.frame(y = c(39L, 198L), x0 = 23L, x1 = 200L))

  # Turning off all three rules draws none.
  no_rules <- drawn_rules(c(
    page,
    typst_table_source(d, c("part", "subject"), frame_top = FALSE, header_rule = FALSE, frame_bottom = FALSE)
  ))
  expect_identical(nrow(no_rules), 0L)
})

test_that("a styled topic table with font, fill, stripe, inset, and gutter compiles without warnings and preserves group keeping and repeats", {
  skip_typst_compile_tests()
  d <- subject_groups(c(4, 4, 8))
  styled <- topic_table(
    d,
    "Subject",
    font_face = "Libertinus Serif",
    font_size = 9,
    font_color = "#1f2937",
    fill_color = "white",
    fill_stripe = "grey95",
    inset = c(x = 6, y = 5),
    gutter_column = 2,
    gutter_row = 2,
    header_fill = "grey90",
    topic_column_fill = "grey97",
    topic_rule = TRUE
  )
  # On seven_row_page, 2pt row-gutter reduces capacity from 7 to 6 body rows
  # per page. Measuring sees the scoped inset and gutter: S02 (4 rows) moves
  # whole to page 2 instead of splitting after 2 rows, while S03 (8 rows > 6)
  # splits cleanly and repeats with its continuation mark on page 3.
  pages <- compile_typst_table(styled, page = seven_row_page)
  rows_per_page <- expect_topic_lines(pages, d, "Subject", continued = "(continued)")
  expect_identical(rows_per_page, c(4L, 6L, 6L))
  expect_identical(first_row_line(pages[[2]]), c("S02", "t1", "r005"))
  expect_identical(first_row_line(pages[[3]]), c("S03", "(continued)", "t3", "r011"))

  # The same styled table compiles silently inside a page wrapper too.
  res <- compile_typst_pages(typst_page_document(list(styled), page = "#set page(paper: \"us-letter\", margin: 1in)"))
  expect_identical(
    res$decisions[c("step", "orientation", "form", "overruns")],
    data.frame(step = 1L, orientation = "portrait", form = 0L, overruns = "false"),
    ignore_attr = TRUE
  )
})

test_that("keep_groups_min_fill decides whether an outer group moves whole to the next page or splits between its inner groups", {
  skip_typst_compile_tests()
  # Two parts of two subjects (2 and 3 rows) each; a page holds 7 rows. Part
  # 1 fills page 1 to 5/7. Part 2 fits a page: it moves whole to page 2 when
  # 5/7 is at least the fill asked for (0 and the default 0.5), and splits
  # after its first subject when the fill asked for is more (0.9). A subject
  # is never split.
  d <- data.frame(
    part = rep(c("P1", "P2"), each = 5),
    subject = rep(c("S11", "S12", "S21", "S22"), times = c(2, 3, 2, 3)),
    id = sprintf("r%02d", 1:10)
  )
  fills <- c(0, 0.5, 0.9)
  rows <- list()
  for (k in seq_along(fills)) {
    pages <- compile_typst_table(d, c("part", "subject"), page = seven_row_page, topic_keep_groups_min_fill = fills[[k]])
    rows[[k]] <- vapply(pages, function(page) sum(page$text %in% d$id), integer(1))
  }
  expect_identical(rows, list(c(5L, 5L), c(5L, 5L), c(7L, 3L)))
})
