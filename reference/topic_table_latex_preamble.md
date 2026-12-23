# LaTeX preamble for topic tables

A
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
written as LaTeX needs the LaTeX package
[topiclongtable](https://ctan.org/pkg/topiclongtable) in a version that
is newer than the one on CTAN, so topictable includes it. A table
printed in an R Markdown or Quarto document with LaTeX or PDF output
adds these lines to the document by itself. For a LaTeX document written
in another way, put them before its `\begin{document}`.

## Usage

``` r
topic_table_latex_preamble()
```

## Value

A character vector of LaTeX source lines.

## Details

The lines hold the package itself, in a `filecontents` environment.
LaTeX writes it as `topiclongtable.sty` next to the document, unless a
file of that name is there already; an older version there is an error
that says to delete it. The lines also load the packages it needs:
`colortbl`, `longtable`, `multirow`, `xcolor` and `zref`, which TeX
distributions include. LaTeX from October 2019 or later is needed.

## Examples

``` r
tbl <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
document <- c(
  "\\documentclass{article}",
  topic_table_latex_preamble(),
  "\\begin{document}",
  format(tbl, output = "latex"),
  "\\end{document}"
)
tail(document)
#> [1] "1 & a \\\\[0pt]"        "2 & b \\\\[0pt]"        "\\end{longtable}"      
#> [4] "\\end{topiclongtable*}" "\\endgroup"             "\\end{document}"       
```
