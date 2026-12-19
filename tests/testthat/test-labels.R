# typst_escape(): one test per Typst/Pandoc-markdown-significant character,
# per the contract. Each is verified to render literally end-to-end in
# test-typst-compile.R; here we pin the exact escaped string.
test_that("typst_escape escapes '*'", {
  expect_identical(typst_escape("a*b"), "a\\*b")
})

test_that("typst_escape escapes '_'", {
  expect_identical(typst_escape("a_b"), "a\\_b")
})

test_that("typst_escape escapes '#'", {
  expect_identical(typst_escape("a#b"), "a\\#b")
})

test_that("typst_escape escapes '@'", {
  expect_identical(typst_escape("a@b"), "a\\@b")
})

test_that("typst_escape escapes '$'", {
  expect_identical(typst_escape("a$b"), "a\\$b")
})

test_that("typst_escape escapes '<'", {
  expect_identical(typst_escape("a<b"), "a\\<b")
})

test_that("typst_escape escapes '>'", {
  expect_identical(typst_escape("a>b"), "a\\>b")
})

test_that("typst_escape escapes backslash", {
  expect_identical(typst_escape("a\\b"), "a\\\\b")
})

test_that("typst_escape escapes backtick", {
  expect_identical(typst_escape("a`b"), "a\\`b")
})

test_that("typst_escape escapes '['", {
  expect_identical(typst_escape("a[b"), "a\\[b")
})

test_that("typst_escape escapes ']'", {
  expect_identical(typst_escape("a]b"), "a\\]b")
})

test_that("typst_escape escapes every character that starts Typst markup, each wherever it stands", {
  specials <- c("\\", "*", "_", "#", "@", "$", "<", ">", "`", "[", "]", "/", "=", "-", "+", "~", "'", "\"", "^")
  expect_identical(.typst_specials, specials)
  for (ch in specials) {
    expect_identical(typst_escape(ch), paste0("\\", ch))
    expect_identical(typst_escape(paste0("a", ch, "b ", ch)), paste0("a\\", ch, "b \\", ch))
  }
})

test_that("typst_escape escapes '^' and a leading ':' so captions stay plain text under Pandoc and Typst", {
  expect_identical(typst_escape("Area (m^2^)"), "Area (m\\^2\\^)")
  expect_identical(typst_escape(":::"), "\\:::")
  expect_identical(typst_escape("::: note"), "\\::: note")
  expect_identical(typst_escape(": Foo"), "\\: Foo")
  expect_identical(typst_escape("  ::: note"), "  \\::: note")
  expect_identical(typst_escape("\n:::"), " \\:::")
  # A colon inside text is not a Pandoc div or caption trigger and stays unescaped.
  expect_identical(typst_escape("a:b"), "a:b")
  expect_identical(typst_escape("2024-01-05 10:00:00"), "2024\\-01\\-05 10:00:00")
})

test_that("typst_escape escapes a period next to another one or at the end of a word, and no other", {
  expect_identical(typst_escape("wait..."), "wait\\.\\.\\.")
  expect_identical(typst_escape("a..b"), "a\\.\\.b")
  expect_identical(typst_escape("1. x"), "1\\. x")
  expect_identical(typst_escape("end."), "end\\.")
  expect_identical(typst_escape("."), "\\.")
  expect_identical(typst_escape("1.5 lambda.z"), "1.5 lambda.z")
})

test_that("typst_escape escapes every special character in one string, in order", {
  raw <- "a*b_c#d@e$f<g>h\\i`j[k]l/m=n-o+p~q'r\"s. t"
  expect_identical(
    typst_escape(raw),
    "a\\*b\\_c\\#d\\@e\\$f\\<g\\>h\\\\i\\`j\\[k\\]l\\/m\\=n\\-o\\+p\\~q\\'r\\\"s\\. t"
  )
})

test_that("typst_escape leaves ordinary text untouched, and missing and empty text as they are", {
  expect_identical(typst_escape("Cars with 8 cylinders (4.5 L), 10% off; x^2 & {y}"), "Cars with 8 cylinders (4.5 L), 10% off; x\\^2 & {y}")
  expect_identical(typst_escape(c(NA, "", "a-b")), c(NA, "", "a\\-b"))
  expect_identical(typst_escape(character(0)), character(0))
})

test_that("typst_escape writes a line end, with the spaces and line ends around it, as one space", {
  expect_identical(typst_escape("a\nb"), "a b")
  # A blank line, empty or of spaces only, is no paragraph break.
  expect_identical(typst_escape(c("a\n\nb", "a\n \t\nb", "a \r\n\r\n b")), c("a b", "a b", "a b"))
  expect_identical(typst_escape("\na\n"), " a ")
  # Spaces that are not at a line end are left as they are.
  expect_identical(typst_escape("a  b\tc"), "a  b\tc")
})

test_that("typst_escape_df escapes character and factor columns only", {
  d <- data.frame(
    chr = "a*b",
    fct = factor("a_b"),
    num = 1.5
  )
  d_esc <- typst_escape_df(d)
  expect_identical(d_esc$chr, "a\\*b")
  expect_identical(as.character(d_esc$fct), "a\\_b")
  expect_identical(d_esc$num, 1.5)
})

test_that("typst_escape_df escapes duplicate-named columns each once", {
  d <- data.frame(a = c("*1*", "*2*"), a = c("*3*", "*4*"), check.names = FALSE)
  d_esc <- typst_escape_df(d)
  expect_identical(d_esc[[1]], c("\\*1\\*", "\\*2\\*"))
  expect_identical(d_esc[[2]], c("\\*3\\*", "\\*4\\*"))
  d_fct <- data.frame(f = factor("a_b"), f = factor("c_d"), check.names = FALSE)
  d_fct_esc <- typst_escape_df(d_fct)
  expect_identical(as.character(d_fct_esc[[1]]), "a\\_b")
  expect_identical(as.character(d_fct_esc[[2]]), "c\\_d")
})

test_that("typst_escape and typst_escape_df reject wrong input types with classed errors", {
  expect_error(typst_escape(123), regexp = "`x` must be a character vector", class = "topictable_error_typst_escape")
  expect_error(typst_escape(NULL), regexp = "`x` must be a character vector", class = "topictable_error_typst_escape")
  expect_error(typst_escape_df(list(a = "x")), regexp = "`x` must be a data.frame", class = "topictable_error_data_frame")
})
