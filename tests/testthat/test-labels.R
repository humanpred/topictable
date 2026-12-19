# escape_typst(): one test per Typst/Pandoc-markdown-significant character,
# per the contract. Each is verified to render literally end-to-end in
# test-typst-compile.R; here we pin the exact escaped string.
test_that("escape_typst escapes '*'", {
  expect_identical(escape_typst("a*b"), "a\\*b")
})

test_that("escape_typst escapes '_'", {
  expect_identical(escape_typst("a_b"), "a\\_b")
})

test_that("escape_typst escapes '#'", {
  expect_identical(escape_typst("a#b"), "a\\#b")
})

test_that("escape_typst escapes '@'", {
  expect_identical(escape_typst("a@b"), "a\\@b")
})

test_that("escape_typst escapes '$'", {
  expect_identical(escape_typst("a$b"), "a\\$b")
})

test_that("escape_typst escapes '<'", {
  expect_identical(escape_typst("a<b"), "a\\<b")
})

test_that("escape_typst escapes '>'", {
  expect_identical(escape_typst("a>b"), "a\\>b")
})

test_that("escape_typst escapes backslash", {
  expect_identical(escape_typst("a\\b"), "a\\\\b")
})

test_that("escape_typst escapes backtick", {
  expect_identical(escape_typst("a`b"), "a\\`b")
})

test_that("escape_typst escapes '['", {
  expect_identical(escape_typst("a[b"), "a\\[b")
})

test_that("escape_typst escapes ']'", {
  expect_identical(escape_typst("a]b"), "a\\]b")
})

test_that("escape_typst escapes every character that starts Typst markup, each wherever it stands", {
  specials <- c("\\", "*", "_", "#", "@", "$", "<", ">", "`", "[", "]", "/", "=", "-", "+", "~", "'", "\"", "^")
  expect_identical(.typst_specials, specials)
  for (ch in specials) {
    expect_identical(escape_typst(ch), paste0("\\", ch))
    expect_identical(escape_typst(paste0("a", ch, "b ", ch)), paste0("a\\", ch, "b \\", ch))
  }
})

test_that("escape_typst escapes '^' and a leading ':' so captions stay plain text under Pandoc and Typst", {
  expect_identical(escape_typst("Area (m^2^)"), "Area (m\\^2\\^)")
  expect_identical(escape_typst(":::"), "\\:::")
  expect_identical(escape_typst("::: note"), "\\::: note")
  expect_identical(escape_typst(": Foo"), "\\: Foo")
  expect_identical(escape_typst("  ::: note"), "  \\::: note")
  expect_identical(escape_typst("\n:::"), " \\:::")
  # A colon inside text is not a Pandoc div or caption trigger and stays unescaped.
  expect_identical(escape_typst("a:b"), "a:b")
  expect_identical(escape_typst("2024-01-05 10:00:00"), "2024\\-01\\-05 10:00:00")
})

test_that("escape_typst escapes a period next to another one or at the end of a word, and no other", {
  expect_identical(escape_typst("wait..."), "wait\\.\\.\\.")
  expect_identical(escape_typst("a..b"), "a\\.\\.b")
  expect_identical(escape_typst("1. x"), "1\\. x")
  expect_identical(escape_typst("end."), "end\\.")
  expect_identical(escape_typst("."), "\\.")
  expect_identical(escape_typst("1.5 lambda.z"), "1.5 lambda.z")
})

test_that("escape_typst escapes every special character in one string, in order", {
  raw <- "a*b_c#d@e$f<g>h\\i`j[k]l/m=n-o+p~q'r\"s. t"
  expect_identical(
    escape_typst(raw),
    "a\\*b\\_c\\#d\\@e\\$f\\<g\\>h\\\\i\\`j\\[k\\]l\\/m\\=n\\-o\\+p\\~q\\'r\\\"s\\. t"
  )
})

test_that("escape_typst leaves ordinary text untouched, and missing and empty text as they are", {
  expect_identical(escape_typst("Cars with 8 cylinders (4.5 L), 10% off; x^2 & {y}"), "Cars with 8 cylinders (4.5 L), 10% off; x\\^2 & {y}")
  expect_identical(escape_typst(c(NA, "", "a-b")), c(NA, "", "a\\-b"))
  expect_identical(escape_typst(character(0)), character(0))
})

test_that("escape_typst writes a line end, with the spaces and line ends around it, as one space", {
  expect_identical(escape_typst("a\nb"), "a b")
  # A blank line, empty or of spaces only, is no paragraph break.
  expect_identical(escape_typst(c("a\n\nb", "a\n \t\nb", "a \r\n\r\n b")), c("a b", "a b", "a b"))
  expect_identical(escape_typst("\na\n"), " a ")
  # Spaces that are not at a line end are left as they are.
  expect_identical(escape_typst("a  b\tc"), "a  b\tc")
})

test_that("escape_typst_df escapes character and factor columns only", {
  d <- data.frame(
    chr = "a*b",
    fct = factor("a_b"),
    num = 1.5
  )
  d_esc <- escape_typst_df(d)
  expect_identical(d_esc$chr, "a\\*b")
  expect_identical(as.character(d_esc$fct), "a\\_b")
  expect_identical(d_esc$num, 1.5)
})

test_that("escape_typst_df escapes duplicate-named columns each once", {
  d <- data.frame(a = c("*1*", "*2*"), a = c("*3*", "*4*"), check.names = FALSE)
  d_esc <- escape_typst_df(d)
  expect_identical(d_esc[[1]], c("\\*1\\*", "\\*2\\*"))
  expect_identical(d_esc[[2]], c("\\*3\\*", "\\*4\\*"))
  d_fct <- data.frame(f = factor("a_b"), f = factor("c_d"), check.names = FALSE)
  d_fct_esc <- escape_typst_df(d_fct)
  expect_identical(as.character(d_fct_esc[[1]]), "a\\_b")
  expect_identical(as.character(d_fct_esc[[2]]), "c\\_d")
})

test_that("escape_typst and escape_typst_df reject wrong input types with classed errors", {
  expect_error(escape_typst(123), regexp = "`x` must be a character vector", class = "topictable_error_escape_typst")
  expect_error(escape_typst(NULL), regexp = "`x` must be a character vector", class = "topictable_error_escape_typst")
  expect_error(escape_typst_df(list(a = "x")), regexp = "`x` must be a data.frame", class = "topictable_error_data_frame")
})
