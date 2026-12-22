test_that("latex_escape() escapes every special character", {
  expect_identical(
    latex_escape(c("a\\b", "{x}", "a&b", "50%", "$1", "#1", "a_b", "~", "^", "<", ">", "|", "\"", "'", "`", "[1]")),
    c(
      "a\\textbackslash{}b", "\\{x\\}", "a\\&b", "50\\%", "\\$1", "\\#1", "a\\_b", "\\textasciitilde{}",
      "\\textasciicircum{}", "\\textless{}", "\\textgreater{}", "\\textbar{}", "\\textquotedbl{}",
      "\\textquotesingle{}", "\\textasciigrave{}", "{[}1{]}"
    )
  )
})

test_that("latex_escape() breaks ligatures, a leading star and line ends", {
  expect_identical(latex_escape(c("a---b", ",,", "a-b")), c("a-{}-{}-b", ",{},", "a-b"))
  expect_identical(latex_escape(c("*a*b", "a \n\n b")), c("{*}a*b", "a b"))
  expect_identical(latex_escape(character(0)), character(0))
  expect_identical(latex_escape(c("", NA)), c("", NA))
})

test_that("latex_escape() refuses what is not text", {
  expect_error(latex_escape(1), class = "topictable_error_latex_escape")
  expect_error(latex_escape(NULL), class = "topictable_error_latex_escape")
})
