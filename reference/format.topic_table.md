# Format, print, and knit a `topic_table`

Convert a
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
object to Typst or LaTeX source lines
([`format()`](https://rdrr.io/r/base/format.html)), a single source
string ([`as.character()`](https://rdrr.io/r/base/character.html)),
print the source ([`print()`](https://rdrr.io/r/base/print.html)), or
emit a fenced raw block for Quarto/knitr (`knit_print()`).

## Usage

``` r
# S3 method for class 'topic_table'
format(x, ..., output = c("typst", "latex"))

# S3 method for class 'topic_table'
as.character(x, ...)

# S3 method for class 'topic_table'
print(x, ...)

# S3 method for class 'topic_table'
knit_print(x, ...)
```

## Arguments

- x:

  A `topic_table` object.

- ...:

  For [`as.character()`](https://rdrr.io/r/base/character.html) and
  [`print()`](https://rdrr.io/r/base/print.html), passed to
  [`format()`](https://rdrr.io/r/base/format.html); otherwise unused.

- output:

  The language of the source: `"typst"` or `"latex"`. `knit_print()`
  chooses it from the format of the document.

## Value

- [`format()`](https://rdrr.io/r/base/format.html) returns a character
  vector of source lines.

- [`as.character()`](https://rdrr.io/r/base/character.html) returns a
  single string of source lines joined with `"\n"`.

- [`print()`](https://rdrr.io/r/base/print.html) writes the formatted
  lines with [`cat()`](https://rdrr.io/r/base/cat.html) and returns `x`
  invisibly.

- `knit_print()` returns a
  [`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
  object containing the fenced raw block: `{=latex}` where the document
  is knitted to LaTeX or PDF, `{=typst}` otherwise. In a `.Rnw` document
  it is the LaTeX source without a fence.

## LaTeX output

As LaTeX, a table is a `longtable` whose topic values are merged, and
repeated with the continuation mark at the top of each page, by the
LaTeX package [topiclongtable](https://ctan.org/pkg/topiclongtable).
topictable includes that package, and a document knitted to LaTeX or PDF
gets it by itself; see
[`topic_table_latex_preamble()`](https://humanpred.github.io/topictable/reference/topic_table_latex_preamble.md)
for other documents, `.Rnw` files among them. LaTeX has to run several
times, which Quarto, R Markdown and `latexmk` do when they need to.

The table differs from the one in Typst in these ways:

- With `topic_layout = "auto"`, topic columns move to the heading line,
  the outermost first, one more at a time, while the table is wider than
  the line of text, until it fits or all of them have moved. LaTeX does
  so from the widths of its previous run. A document with several such
  tables of more than a page can take up to about ten runs. Quarto and R
  Markdown allow that many; `latexmk` stops at five unless `$max_repeat`
  is set higher.

- A table narrower than its heading lines is widened, up to the width of
  the line of text. A longer heading line wraps.

- A column without a value in `widths` is as wide as its longest cell,
  and its text does not wrap. Topic columns are such columns. Set
  `widths`, or `topic_layout = "auto"`, where a table is wider than the
  page. A fraction such as `"2fr"` needs a table in which every column
  has a width.

- The continuation mark is always shown, and its width counts for the
  column.

- A topic value in the middle or at the bottom is placed by the number
  of its rows, not by their height, so it is off where cells beside it
  wrap.

- `raw_cols` are LaTeX source rather than Typst markup.

- Dashed and dotted rules, font families, transparent colors, `gutter`,
  `header$inset`, `header$align$vertical`, every `inset` but `x`, group
  rules together with a grid, and a fill behind topic values that are
  not at the top of their cell are an error of class
  `"topictable_error_latex"`.

- The page wrapper
  ([`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md))
  is for Typst only.

## Examples

``` r
tbl <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
format(tbl)
#> [1] "#table("                                                                   
#> [2] "  columns: 2,"                                                             
#> [3] "  align: (right, left,),"                                                  
#> [4] "  stroke: none,"                                                           
#> [5] "  table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),"
#> [6] "  [1], [a],"                                                               
#> [7] "  [2], [b],"                                                               
#> [8] "  table.hline(),"                                                          
#> [9] ")"                                                                         
as.character(tbl)
#> [1] "#table(\n  columns: 2,\n  align: (right, left,),\n  stroke: none,\n  table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),\n  [1], [a],\n  [2], [b],\n  table.hline(),\n)"
print(tbl)
#> #table(
#>   columns: 2,
#>   align: (right, left,),
#>   stroke: none,
#>   table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),
#>   [1], [a],
#>   [2], [b],
#>   table.hline(),
#> )
print(tbl, output = "latex")
#> \begingroup
#> \TopicSetup{continued={(continued)},vertical=top,width=natural,rules=none,rule-space=false,keep-groups=true,keep-groups-min-fill=0.5,headings=0}
#> \begin{topiclongtable*}
#> \begin{longtable}{FrTl}
#> \hline
#> {\bfseries x} & {\bfseries y} \\
#> \hline
#> \endhead
#> \hline
#> \endlastfoot
#> 1 & a \\[0pt]
#> 2 & b \\[0pt]
#> \end{longtable}
#> \end{topiclongtable*}
#> \endgroup
```
