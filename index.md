# topictable

`topictable` formats a data frame as raw Typst `#table(...)`, LaTeX
`longtable` or HTML `<table>` source with repeating column headers and
optional repeating topic columns whose group values reappear at the top
of each page a group continues onto. It supports:

- **Topic layouts**: keep topic columns at the left of the table
  (`"column"`, like the LaTeX package
  [topiclongtable](https://ctan.org/pkg/topiclongtable)), place them in
  a repeating heading line (`"header"`), mix outer heading lines with
  inner topic columns, or let the output choose by the width of the
  table (`"auto"`).
- **Continuation marks**: mark repeated topic values (default
  `"(continued)"`) only where the mark fits without adding lines or
  changing row heights.
- **Formatting and escaping**: Typst-safe escaping
  ([`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md),
  [`typst_escape_df()`](https://humanpred.github.io/topictable/reference/typst_escape_df.md)),
  minus signs (U+2212) in numeric columns, per-column alignment, track
  widths, leading row-header columns, and raw Typst markup columns.
- **LaTeX output**: the same tables in documents knitted to LaTeX or
  PDF, with the LaTeX package they need included.
- **HTML output**: the same tables in documents knitted to HTML, with
  topic values that stay in view while their group scrolls by.
- **Page orientation wrapper**: measure one or more tables in Typst to
  choose portrait or landscape orientation and a shared topic layout
  across a family of tables
  ([`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
  [`topic_table_page_slot()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
  [`topic_table_page_close()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)).

## Installation

Install the development version from GitHub:

``` r

# install.packages("pak")
pak::pak("humanpred/topictable")
```

Compiling the tables needs [Typst](https://typst.app/), which
[Quarto](https://quarto.org/) includes.

## Example

Create a `topic_table` from a data frame whose topic groups are
contiguous and inspect the generated Typst source with
[`format()`](https://rdrr.io/r/base/format.html):

``` r

library(topictable)

d <- data.frame(
  Subject = c("S01", "S01", "S01", "S02", "S02"),
  Time = c(0, 1, 2, 0, 1),
  Concentration = c(0.0, 12.4, 8.1, 0.0, 15.2)
)

tbl <- topic_table(
  d,
  topic_cols = "Subject",
  caption = "Concentrations by subject"
)

cat(format(tbl), sep = "\n")
```

## LaTeX and PDF documents

In a Quarto document with `format: pdf`, or an R Markdown document with
`output: pdf_document`, printing a `topic_table` writes LaTeX, and adds
the LaTeX package [topiclongtable](https://ctan.org/pkg/topiclongtable),
which topictable includes, to the document. For other LaTeX documents,
use `format(tbl, output = "latex")` in the body and
[`topic_table_latex_preamble()`](https://humanpred.github.io/topictable/reference/topic_table_latex_preamble.md)
in the preamble.
[`?format.topic_table`](https://humanpred.github.io/topictable/reference/format.topic_table.md)
lists what differs from Typst.

## HTML documents

In a document knitted to HTML, printing a `topic_table` writes an HTML
table with the styles it needs. With `topic_layout = "auto"`, topic
columns move into heading lines when the window is too narrow for them.
For other pages, use `format(tbl, output = "html")`. Browsers do not
repeat a topic value on the next printed page, so use Typst or LaTeX for
documents that are made for paper.

## Using in Quarto (`format: typst`)

In a Quarto document targeting Typst, emit
[`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md)
once at the top level before your table figures (so long tables can
break across pages and captions stay with their first rows), then print
a `topic_table` object inside a Quarto table div. Its
[`knitr::knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html)
method returns a fenced `{=typst}` block via
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html),
so no `results='asis'` chunk option is required for the table chunk:

```` markdown
---
title: "Subject Listings"
format: typst
---

```{r echo=FALSE, results='asis'}
library(topictable)
cat("```{=typst}\n", paste(unname(typst_figure_rules()), collapse = "\n"), "\n```\n\n", sep = "")
```

::: {#tbl-conc}

```{r echo=FALSE}
d <- data.frame(
  Subject = rep(c("S01", "S02"), each = 3),
  Time = rep(c(0, 1, 2), 2),
  Concentration = c(0.0, 12.4, 8.1, 0.0, 15.2, 9.7)
)
topic_table(d, topic_cols = "Subject", caption = "Concentrations by subject")
```

Concentrations by subject

:::
````
