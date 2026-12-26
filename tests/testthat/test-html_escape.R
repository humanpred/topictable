test_that("html_escape() escapes every character with a meaning in HTML", {
  expect_identical(html_escape("<b a=\"1\" c='2'>&amp;"), "&lt;b a=&quot;1&quot; c=&#39;2&#39;&gt;&amp;amp;")
  expect_identical(html_escape(c("a \r\n\n b", "", "x-1")), c("a b", "", "x-1"))
  expect_identical(html_escape(character(0)), character(0))
  expect_error(html_escape(1), class = "topictable_error_html_escape")
})
