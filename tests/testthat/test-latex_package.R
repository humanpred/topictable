test_that("the preamble holds the whole package and loads it after its file", {
  preamble <- topic_table_latex_preamble()
  sty <- readLines(system.file("tex", "topiclongtable.sty", package = "topictable"))
  open <- which(preamble == "\\begin{filecontents}[nosearch,noheader]{topiclongtable.sty}")
  close <- which(preamble == "\\end{filecontents}")
  expect_identical(preamble[(open + 1L):(close - 1L)], sty)
  expect_identical(which(preamble == "\\usepackage{topiclongtable}"), close + 1L)
  expect_match(preamble[[close + 3L]], "@ifpackagelater{topiclongtable}{2026/12/22}", fixed = TRUE)
  expect_identical(
    preamble[seq_len(open - 1L)],
    c("\\usepackage{xcolor}", "\\usepackage{colortbl}", "\\usepackage{longtable}")
  )
})

test_that("the bundled package has its version, ASCII text and license", {
  sty <- readLines(system.file("tex", "topiclongtable.sty", package = "topictable"))
  expect_false(any(grepl("<<", sty, fixed = TRUE)))
  expect_false(any(grepl("[^ -~\t]", sty)))
  expect_match(readLines(system.file("tex", "LICENSE", package = "topictable"))[[1L]], "MIT")
})

test_that("the dependencies have the form of rmarkdown::latex_dependency()", {
  deps <- .latex_dependencies()
  expect_identical(vapply(deps, `[[`, "", "name"), c("xcolor", "colortbl", "longtable"))
  expect_identical(
    unclass(deps[[1L]]),
    list(name = "xcolor", options = NULL, extra_lines = NULL)
  )
  expect_identical(unique(lapply(deps, class)), list("latex_dependency"))
})
