# Format, print, and knit a `topic_table`

Convert a
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
object to Typst, LaTeX or HTML source lines
([`format()`](https://rdrr.io/r/base/format.html)), a single source
string ([`as.character()`](https://rdrr.io/r/base/character.html)),
print the source ([`print()`](https://rdrr.io/r/base/print.html)), or
emit a fenced raw block for Quarto/knitr (`knit_print()`).

## Usage

``` r
# S3 method for class 'topic_table'
format(x, ..., output = c("typst", "latex", "html"))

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

  The language of the source: `"typst"`, `"latex"` or `"html"`.
  `knit_print()` chooses it from the format of the document.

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
  is knitted to LaTeX or PDF, `{=html}` where it is knitted to HTML or
  Markdown, and `{=typst}` where it is knitted to Typst or without
  Pandoc. Other formats, such as Word, are an error of class
  `"topictable_error_output"`. In a `.Rnw` document it is the LaTeX
  source without a fence.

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

## HTML output

As HTML, a table is a `<table>` whose topic values are merged cells,
after a `<style>` with the rules it needs, so that the lines can be put
in any page. A document knitted to HTML gets it by itself. On screen
there are no pages: a topic value stays at the top of the window while
the rows of its group scroll by, and the continuation mark is not shown.

The table differs from the one in Typst in these ways:

- Text wraps in every column, so a table is too wide only where its
  longest words do not fit. With `topic_layout = "auto"`, topic columns
  then move to the heading line, the outermost first, also when a window
  is made smaller. The width of the words is estimated from their
  letters, so a column can move a little before it has to, or, in a very
  wide font, a little late. A table that does not fit in any form
  scrolls sideways.

- A browser does not repeat a merged cell on the next page of a printed
  document, so there the rows of a group that goes on have no topic
  value. With `topic_keep_groups`, groups that fit on a page are kept
  together (`topic_keep_groups_min_fill` is not used). Use Typst or
  LaTeX for documents that are made for paper.

- Whether the column header repeats on printed pages is up to the
  browser. Heading lines do not repeat.

- Where some columns have a width that is a percentage or a fraction
  (such as `"2fr"`), those without one are as narrow as their words
  allow.

- `raw_cols` are HTML source.

- A page with a bar that stays at its top can cover the topic values.
  Set the CSS property `--topictable-offset` to the height of that bar,
  for example `:root { --topictable-offset: 4rem; }`.

- In Markdown documents, such as `github_document()`, a table is written
  without its `<style>`, because sites such as GitHub remove it. It then
  has the look of the site, and all topics are columns with `"auto"`.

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
print(tbl, output = "html")
#> <style>
#> .topictable.topictable > table {
#>   display: table; width: auto; max-width: none; margin: 0 auto;
#>   border: 0; border-bottom: var(--topictable-bottom, 0); border-collapse: collapse;
#>   background: none; color: inherit; font: inherit; overflow: visible;
#> }
#> .topictable.topictable > table > thead, .topictable.topictable > table > tbody { border: 0; background: none; }
#> .topictable.topictable > table > thead > tr, .topictable.topictable > table > tbody > tr { border: 0; background: none; break-inside: avoid; }
#> .topictable.topictable > table > thead > tr > th, .topictable.topictable > table > tbody > tr > th, .topictable.topictable > table > tbody > tr > td {
#>   padding: var(--topictable-padding, 0.2em 0.5em); border: var(--topictable-grid, 0);
#>   background: var(--topictable-fill, none); color: inherit; font: inherit; text-align: left;
#>   vertical-align: var(--topictable-vertical, top); print-color-adjust: exact; -webkit-print-color-adjust: exact;
#> }
#> .topictable.topictable > table > thead > tr > th {
#>   border-top: var(--topictable-top, var(--topictable-grid, 0));
#>   border-bottom: var(--topictable-header, var(--topictable-grid, 0));
#> }
#> .topictable.topictable > table > tbody > tr.topictable-group > * { border-top: var(--topictable-group, var(--topictable-grid, 0)); }
#> .topictable.topictable > table > tbody:last-child > tr:last-child > *, .topictable.topictable > table > tbody > tr > th.topictable-end {
#>   border-bottom: var(--topictable-bottom, var(--topictable-grid, 0));
#> }
#> .topictable.topictable > table > * > tr > .topictable-side { border-right: var(--topictable-side); }
#> .topictable.topictable > table > * > tr > .topictable-center { text-align: center; }
#> .topictable.topictable > table > * > tr > .topictable-right { text-align: right; }
#> .topictable-value { position: sticky; top: var(--topictable-offset, 0.2em); }
#> .topictable-heading { break-after: avoid; }
#> .topictable-keep > table > tbody { break-inside: avoid; }
#> .topictable-keep > table > tbody > tr:not(.topictable-start) { break-before: avoid; }
#> .topictable-space { container-type: inline-size; }
#> .cell-output-display:has(> .topictable-space) { overflow: visible; }
#> @container (width < 3.3em) { .topictable-below-3_3-0 { overflow-x: auto; } }
#> </style>
#> <div class="topictable-space" style="contain-intrinsic-inline-size: 3.3em">
#> <div class="topictable topictable-below-3_3-0">
#> <table data-quarto-disable-processing="true" data-quarto-bootstrap="false" style="--topictable-top: 1px solid currentcolor; --topictable-header: 1px solid currentcolor; --topictable-bottom: 1px solid currentcolor">
#> <thead style="font-weight: bold"><tr><th scope="col" class="topictable-right">x</th><th scope="col">y</th></tr></thead>
#> <tbody><tr class="topictable-start"><td class="topictable-right">1</td><td>a</td></tr>
#> <tr class="topictable-start"><td class="topictable-right">2</td><td>b</td></tr></tbody>
#> </table>
#> </div>
#> </div>
```
