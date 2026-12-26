# Getting started with topictable

## What topictable does

In a long listing grouped by subject, visit, or treatment, a single
group often spans several pages. When a reader turns to page 5,
repeating only the column headers is not enough to tell whose rows they
are looking at. `topictable` formats a data frame as raw Typst
`#table(...)` source with repeating column headers and repeating *topic
columns*: each group’s label is printed once when the group starts and
repeated automatically at the top of every page the group continues
onto.

The generated output is plain Typst source, ready for Quarto documents
using `format: typst` or for any standalone Typst document.

## A first table

Pass a data frame and the name of one or more grouping columns via
`topic_cols` to
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
(omitting `topic_cols` produces an ordinary repeating-header
`#table(...)` with no topic helpers).
[`format()`](https://rdrr.io/r/base/format.html) returns the Typst
source as a character vector of lines,
[`as.character()`](https://rdrr.io/r/base/character.html) joins them
into a single string, and [`print()`](https://rdrr.io/r/base/print.html)
writes them directly via `cat(format(tbl), sep = "\n")`.

``` r

library(topictable)

d <- data.frame(
  Subject = c("S01", "S01", "S01", "S02", "S02", "S02"),
  Time = c(0, 1, 2, 0, 1, 2),
  Concentration = c(0.0, 12.4, 8.1, 0.0, 15.2, 9.7)
)

tbl <- topic_table(d, topic_cols = "Subject")
length(format(tbl))
```

    [1] 538

The full output of `format(tbl)` includes top-level Typst `#let` helper
definitions followed by the table’s row data, its `table(...)` builder,
and the call that lays out the table. Here are the main parts once;
later sections show only the lines that change. The `topictable-*` names
in these excerpts are internal to the generated source and may change
between versions; they are shown only so you can see what an argument or
option does:

``` typst
// Helper definitions (omitted) ...
#let topictable-topic-continued = [ (continued)]
// ...
#let topictable-topic-heads = ([*Subject*],)
#let topictable-topic-rows = (
  (1, (0,), ([0], [0],)),
  (2, (0,), ([1], [12.4],)),
  (2, (0,), ([2], [8.1],)),
  (1, (1,), ([0], [0],)),
  (2, (1,), ([1], [15.2],)),
  (2, (1,), ([2], [9.7],)),
)
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (right, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => head(level + 1, topictable-topic-heads.at(level))),
    [*Time*], [*Concentration*],
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
// ...
#topictable-topic-guard(layout(size => context {
  let id = here()
  let starts = topictable-topic-starts(id, 6)
  let claim = topictable-topic-width(topictable-topic-table(
    0,
    topictable-topic-plain,
    topictable-topic-plain,
    topictable-topic-claim,
    topictable-topic-plain,
  )) <= size.width
  let cols = topictable-topic-narrow(0, size.width, topictable-topic-head.with(claim: claim), topictable-topic-plain)
  let plan = topictable-topic-plan(0, size.width, cols, topictable-topic-plain)
  [#metadata((caption: none, asked: ("column",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]
  topictable-topic-table(
    0,
    topictable-topic-first,
    topictable-topic-more,
    topictable-topic-head.with(claim: claim),
    topictable-topic-plain,
    starts: starts,
    mark: topictable-topic-mark.with(id),
    plan: plan,
  )
}))
```

## Using topictable in Quarto

In a Quarto document targeting `format: typst`, emit
[`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md)
once at the top level before your tables. Its two Typst `#show` rules
make Quarto table figures breakable across pages (Typst figures do not
break by default) and keep top captions attached to the table’s first
rows:

``` r

rules <- typst_figure_rules()
```

``` typst
#show figure.where(kind: "quarto-float-tbl"): set block(breakable: true)
#show figure.caption.where(kind: "quarto-float-tbl", position: top): set block(sticky: true)
```

Place those rules in their own `{=typst}` block *before* any
`::: {#tbl-...}` div, not inside one. Then put each
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
call inside a `::: {#tbl-...}` div for a cross-referenced caption
(referenced as `@tbl-conc` in text). Because `topic_table` objects have
a [`knitr::knit_print()`](https://rdrr.io/pkg/knitr/man/knit_print.html)
method that emits a fenced `{=typst}` block via
[`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html),
the table chunk itself does not need `output: asis` (or
`results='asis'`):

```` markdown
---
title: "Subject Listings"
format: typst
---

```{r}
#| echo: false
#| output: asis
library(topictable)
cat("```{=typst}\n", paste(unname(typst_figure_rules()), collapse = "\n"), "\n```\n\n", sep = "")
```

::: {#tbl-conc}

```{r}
#| echo: false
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

## LaTeX and PDF documents

The same table prints as LaTeX in a document knitted to LaTeX or PDF,
such as a Quarto document with `format: pdf`. Nothing needs to be set:
topictable adds the LaTeX package it needs, topiclongtable, to the
document, and
[`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md)
is not needed. For a LaTeX document made in another way, put the lines
of
[`topic_table_latex_preamble()`](https://humanpred.github.io/topictable/reference/topic_table_latex_preamble.md)
before its `\begin{document}` and write the table with
`output = "latex"`:

``` r

print(tbl, output = "latex")
```

    \begingroup
    \TopicSetup{continued={(continued)},vertical=top,width=natural,rules=none,rule-space=false,keep-groups=true,keep-groups-min-fill=0.5,headings=0}
    \begin{topiclongtable*}
    \begin{longtable}{FlTrTr}
    \hline
    {\bfseries Subject} & {\bfseries Time} & {\bfseries Concentration} \\
    \hline
    \endhead
    \hline
    \endlastfoot
    \TopicGroupBreak{3}{0}\TopicLine \Topic[S01] & 0 & 0 \\
    \TopicLine \Topic & 1 & 12.4 \\
    \TopicLine \Topic & 2 & 8.1 \\
    \TopicGroupBreak{3}{0}\TopicLine \Topic[S02] & 0 & 0 \\
    \TopicLine \Topic & 1 & 15.2 \\
    \TopicLine \Topic & 2 & 9.7 \\
    \end{longtable}
    \end{topiclongtable*}
    \endgroup

LaTeX lays the table out over several runs, which Quarto, R Markdown and
`latexmk` start by themselves. Columns without a width in `widths` do
not wrap there. Where that makes a table wider than the page,
`topic_layout = "auto"` moves topic columns into heading lines, the
outermost first, until the table fits.
[`?format.topic_table`](https://humanpred.github.io/topictable/reference/format.topic_table.md)
lists all the differences, and an option that LaTeX output cannot follow
is an error.

## HTML documents

In a document knitted to HTML, such as this one, the table prints as
HTML:

``` r

topic_table(d, topic_cols = "Subject", topic_layout = "auto")
```

[TABLE]

Instead of being repeated on each page, a topic value stays in view
while the rows of its group scroll by. With `topic_layout = "auto"`,
topic columns move into heading lines when the window is too narrow for
the table, which you can see by making this window smaller. For a page
made in another way, `format(tbl, output = "html")` gives the source
with the styles it needs.

Browsers do not repeat a merged topic value on the next page when a page
is printed. Use Typst or LaTeX for documents that are made for paper.

## Topic layouts

The `topic_layout` option controls where topic columns are placed. There
are four choices:

- `"column"` (default): keeps every topic column at the left of the
  table with cells spanning their group’s rows, splitting at page
  breaks. Pick this when topic values are short and the table fits
  comfortably in the available width.
- `"header"`: places all topic columns into a full-width repeating
  heading line (`table.header(level: 2, ...)`) above each group’s rows,
  taking no column width of its own. Pick this for wide tables or long
  topic labels (requires at least one non-topic column). Set
  `topic_labels = TRUE` to prefix each value with its column name.
- Mixed: a character vector with `"header"` for the outermost topic
  columns and `"column"` for inner ones (either in order or named by
  column; `"header"` must come before `"column"`). Pick this when a
  multi-level table is too wide to keep every topic column on the left.
- `"auto"`: lets Typst pick at compile time, starting from all topic
  columns as columns and moving outer columns into the heading line one
  by one until the table fits without any topic column becoming narrower
  than its longest word or any topic value exceeding page height.

``` r

d_nested <- data.frame(
  Treatment = c("Placebo", "Placebo", "Placebo", "Placebo", "Active", "Active"),
  Subject = c("S01", "S01", "S02", "S02", "S03", "S03"),
  Visit = c("Day 1", "Day 2", "Day 1", "Day 2", "Day 1", "Day 2"),
  Concentration = c(0.0, 4.2, 0.0, 3.8, 0.0, 14.5)
)

tt_col <- topic_table(d_nested, c("Treatment", "Subject"), topic_layout = "column")
tt_hdr <- topic_table(
  d_nested, c("Treatment", "Subject"),
  topic_layout = "header",
  topic_labels = TRUE
)
tt_mix <- topic_table(
  d_nested, c("Treatment", "Subject"),
  topic_layout = c(Treatment = "header", Subject = "column")
)
tt_auto <- topic_table(d_nested, c("Treatment", "Subject"), topic_layout = "auto")
```

Each layout records which topic columns go in the heading line and which
stay as columns (with `"auto"` calling
`topictable-topic-fitting(size.width)` to choose `form` at compile
time):

``` typst
// column:
[#metadata((caption: none, asked: ("column", "column",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]
// header (with topic_labels = TRUE):
#let topictable-topic-pieces = (
  ([Treatment: Placebo], [Treatment: Active],),
  ([Subject: S01], [Subject: S02], [Subject: S03],),
)
[#metadata((caption: none, asked: ("header", "header",), heading: topictable-topic-names.slice(0, 2), columns: topictable-topic-names.slice(2)))<topictable-topic-form>]
// mixed:
[#metadata((caption: none, asked: ("header", "column",), heading: topictable-topic-names.slice(0, 1), columns: topictable-topic-names.slice(1)))<topictable-topic-form>]
// auto:
let form = topictable-topic-fitting(size.width)
[#metadata((caption: none, asked: ("auto",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]
```

## Several topic columns

Give `topic_cols` in outer-to-inner order (such as
`c("Treatment", "Subject")`). In `"column"` layout, an outer topic cell
spans all of its inner groups, and starting a new outer group always
starts a new inner group as well. (If your data frame is already grouped
with
[`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html),
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
takes `topic_cols` from the grouping variables when omitted.)

By default, when topic columns are shown as columns, `topictable` keeps
fitting topic groups together across page breaks
(`topic_keep_groups = TRUE`). It moves a group to the next page only
when the current page is already at least half full
(`topic_keep_groups_min_fill = 0.5`); for groups further out the
threshold rises (0.75 one level out, then 0.875, and so on), so inner
groups are kept together more readily than outer ones. Keeping groups
together has no effect on topic columns placed in the heading line. Both
are topic options (`keep_groups` and `keep_groups_min_fill` inside
[`topictable_options_topic()`](https://humanpred.github.io/topictable/reference/topictable_options_topic.md));
see [Options: styling topic
tables](https://humanpred.github.io/topictable/articles/options.md)
([`vignette("options", package = "topictable")`](https://humanpred.github.io/topictable/articles/options.md))
for details. Adding `topic_rule = TRUE` draws horizontal divider rules
between groups (across all inner columns on an outer change, and
starting at the inner topic column on an inner change).

``` r

tt_keep <- topic_table(
  d_nested,
  c("Treatment", "Subject"),
  topic_keep_groups_min_fill = 0.75,
  topic_rule = TRUE
)
```

``` typst
let min-fill = 0.75
// ...
cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })
```

The rows of every topic group must be **contiguous** (one unbroken run
per combination of outer-to-inner topic values). Groups may appear in
any order — they do not need to be alphabetical — so sorting or ordering
the data frame by the topic columns before calling
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
is the simplest way to ensure contiguity. If a group’s rows are split
across separate runs,
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
raises an error naming the split group:

``` r

d_split <- d_nested[c(1, 5, 2, 3, 4, 6), ]
tryCatch(
  topic_table(d_split, c("Treatment", "Subject")),
  error = function(e) conditionMessage(e)
)
```

    [1] "`x` has rows of one topic group in separate runs (Treatment = \"Placebo\"); put each group's rows together before calling `topic_table()`."

## Continuation marks

When a topic group continues onto a new page, its repeated label is
followed by `"(continued)"` by default — only where the mark fits
without adding lines or changing row heights. Pass a single non-blank
string to `topic_continued` to change the mark, or `NA` to omit it
completely (use `NA`, never `NULL` or `""`, for no mark: `""` is
refused, and `NULL` keeps the default).

``` r

tt_cont_default <- topic_table(d, "Subject")
tt_cont_custom <- topic_table(d, "Subject", topic_continued = "(cont.)")
tt_cont_none <- topic_table(d, "Subject", topic_continued = NA)
```

``` typst
// default:
#let topictable-topic-continued = [ (continued)]
// custom:
#let topictable-topic-continued = [ (cont.)]
// none (NA):
#let topictable-topic-continued = []
```

## Formatting cells

[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
escapes all non-raw cell text and column names automatically so Typst
markup characters (such as `*`, `_`, `#`, `$`, `@`, `<`, `>`, `[`, `]`,
`/`, `=`, `-`, `+`, `~`, `'`, `"`, `^`, and `\`) render literally. Do
not pre-escape a data frame before passing it to
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md).
Use
[`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md)
directly when placing literal text into captions or raw markup cells,
and
[`typst_escape_df()`](https://humanpred.github.io/topictable/reference/typst_escape_df.md)
when escaping character and factor columns for hand-built Typst outside
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md):

``` r

typst_escape(c("a*b_c", "1. item", "http://example.com"))
```

    [1] "a\\*b\\_c"              "1\\. item"              "http:\\/\\/example.com"

``` r

typst_escape_df(data.frame(Note = "a*b", Group = factor("g_1"), Value = -1.5))
```

       Note Group Value
    1 a\\*b g\\_1  -1.5

The `minus_sign` option and several arguments of
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
control how data columns and metadata are formatted:

- **Minus signs**: numeric columns
  ([`is.numeric()`](https://rdrr.io/r/base/numeric.html)) use the
  Unicode minus sign (`\u{2212}`) for negative numbers and exponents by
  default (`minus_sign = TRUE`), while hyphens in text, factors, dates,
  and column names stay hyphen-minus (`\-`). Set `minus_sign = FALSE`
  (in `...` or in
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md))
  to disable this.
- **`align`**: `"left"`, `"right"`, or `"center"` for the data columns
  (default: numeric columns right, others left). A named vector may omit
  columns (omitted columns keep their defaults); an unnamed vector must
  match the number of data columns.
- **`widths`**: Typst track sizes (`"auto"`, lengths such as `"3cm"` or
  `"40%"`, or fractions such as `"2fr"`) for the data columns. Unlike
  `align`, a named `widths` vector must name every data column once.
- **`header_cols`**: number of leading data columns that act as row
  headers, separated from the remaining columns by a vertical rule
  (`table.vline()`).
- **`raw_cols`**: names of data columns whose cells already contain
  Typst markup and are emitted verbatim without escaping.
- **`caption`**: a single string (or `NA` for none) that names the table
  in Typst compile errors and metadata; it is not printed inside
  `#table(...)` because Quarto’s table div supplies the visible caption.

``` r

d_fmt <- data.frame(
  Subject = c("S01", "S01", "S02", "S02"),
  Metric = c("C_max", "Change*", "C_max", "Change*"),
  Value = c(12.4, -1.5, 15.2, -0.8),
  Formula = c("$C_0$", "$Delta C$", "$C_0$", "$Delta C$")
)

tt_fmt <- topic_table(
  d_fmt,
  topic_cols = "Subject",
  caption = "Summary metrics by subject",
  align = c(Metric = "center"),
  widths = c(Metric = "3cm", Value = "auto", Formula = "3cm"),
  header_cols = 1,
  raw_cols = "Formula"
)
```

``` typst
#let topictable-topic-rows = (
  (1, (0,), ([C\_max], [12.4], [$C_0$],)),
  (2, (0,), ([Change\*], [\u{2212}1.5], [$Delta C$],)),
  (1, (1,), ([C\_max], [15.2], [$C_0$],)),
  (2, (1,), ([Change\*], [\u{2212}0.8], [$Delta C$],)),
)
// ...
table(
  columns: (auto,) * (1 - form) + (3cm, auto, 3cm,),
  align: (left,) * (1 - form) + (center, right, left,),
  stroke: none,
  table.vline(x: 2 - form),
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => head(level + 1, topictable-topic-heads.at(level))),
    [*Metric*], [*Value*], [*Formula*],
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
// ...
[#metadata((caption: "Summary metrics by subject", asked: ("column",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]
```

## Choosing page orientation for a family of tables

When a document contains several related tables (such as one listing per
study), wrapping them with
[`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
[`topic_table_page_slot()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
and
[`topic_table_page_close()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
lets Typst measure all of them together and pick one page orientation
(portrait or landscape) and, with `topic_layout = "auto"`, one shared
topic layout across the whole family. Pass `labels` to record table
labels (using `NA` for any unlabeled table), and place the open and
close calls at the top level of the Typst document — not inside a Quarto
div, callout, or list — with each table’s figure div surrounding its
slot.

``` r

t1 <- topic_table(d, topic_cols = "Subject", caption = "Study A", topic_layout = "auto")
t2 <- topic_table(d, topic_cols = "Subject", caption = "Study B", topic_layout = "auto")

page_open <- topic_table_page_open(
  list(t1, t2),
  labels = c("tbl-study-a", "tbl-study-b")
)
slot_1 <- topic_table_page_slot(1)
slot_2 <- topic_table_page_slot(2)
page_close <- topic_table_page_close()
```

[`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
writes the wrapper definitions and each table’s member dictionary,
ending with the `#topictable-page(...)[` call; each slot emits a
`#metadata(...)<topictable-page-slot>` placeholder, and
[`topic_table_page_close()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
closes the block with `]`:

``` typst
// ... page wrapper and member definitions ...
#topictable-page((topictable-page-member-1, topictable-page-member-2,), asked: "auto", limit: auto)[
#metadata(0)<topictable-page-slot>
#metadata(1)<topictable-page-slot>
]
```

You can also force an orientation or tune the wrapping threshold with
the `page_orientation` and `page_limit` options, passed to
[`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
in `...` or `options`; see [Options: styling topic
tables](https://humanpred.github.io/topictable/articles/options.md) for
details.

## Styling

Visual options — fonts, colors, fills, row striping, rules, padding, and
session-wide themes — can be passed directly in `...` or bundled into a
reusable
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
object:

``` r

tt_styled <- topic_table(d, "Subject", header_fill = "grey90", topic_rule = TRUE)
```

``` typst
cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (right, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => table.cell(fill: rgb("#e5e5e5ff"), head(level + 1, topictable-topic-heads.at(level)))),
    table.cell(fill: rgb("#e5e5e5ff"), [*Time*]), table.cell(fill: rgb("#e5e5e5ff"), [*Concentration*]),
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
```

For the full options system — option groups, colors,
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md),
[`update()`](https://rdrr.io/r/stats/update.html), and
`options(topictable.options = ...)` — see [Options: styling topic
tables](https://humanpred.github.io/topictable/articles/options.md)
([`vignette("options", package = "topictable")`](https://humanpred.github.io/topictable/articles/options.md)).
