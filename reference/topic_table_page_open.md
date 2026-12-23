# Wrap a sequence of topic tables in a Typst page-orientation decision

Emits the Typst source that opens (`topic_table_page_open()`), marks the
position of each table inside (`topic_table_page_slot()`), and closes
(`topic_table_page_close()`) a page wrapper around one or more
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
objects. Arbitrary content (such as Quarto figure divs and footnotes)
can stand between the opening, the slots, and the close.

## Usage

``` r
topic_table_page_open(tables, labels = NULL, options = NULL, ...)

topic_table_page_slot(index)

topic_table_page_close()
```

## Arguments

- tables:

  A non-empty list of
  [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  objects.

- labels:

  `NULL` (no labels), a character vector (or all-`NA` atomic vector) of
  the same length as `tables`, or a list of the same length whose
  elements are non-empty strings, `NA`, or `NULL`. `NA` (in a vector or
  as a list element) means no label; empty or blank strings are refused.

- options:

  `NULL` (use the session default from
  `getOption("topictable.options")`, or package defaults), a
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  object, or a plain named list of options. Page wrapper settings live
  in `page$orientation` (`"auto"`, `"portrait"`, or `"landscape"`;
  default `"auto"`) and `page$limit` (`NA` for the automatic height
  ratio, or a single positive finite number).

- ...:

  Flattened option overrides routed like
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  (for example `page_orientation = "landscape"`, `page_limit = 1.25`),
  taking precedence over `options`. Only page options apply here; others
  given in `...` are an error, and in `options` they are ignored.

- index:

  A single positive whole number (1-indexed) identifying the table slot
  in the wrapper.

## Value

- `topic_table_page_open()` returns a character vector of Typst source
  lines that define the wrapper, its members, and open the wrapper
  block.

- `topic_table_page_slot()` returns a single line of Typst source for
  the `index`-th table slot.

- `topic_table_page_close()` returns a single line of Typst source
  (`"]"`) that closes the wrapper block.

## Details

**The caller's guarantee.** The wrapper must be placed at the top level
of the Typst document: not inside a Quarto div (a callout, a layout of
columns), a list, or a Typst block, box, grid or page header. Typst
refuses to change the page inside any of these, with the compile error
`"page configuration is not allowed inside of containers"`, which stops
the document, and Typst cannot tell from inside the wrapper where it is.
Where a table goes on the document's own page the wrapper writes no page
and nothing fails, so the error comes only with a table that changes the
page.

The wrapper chooses the orientation of the pages its tables are on once
for all of them, so that tables with the same columns look alike. The
tables, together with anything written around their slots inside the
wrapper (captions, footnotes), are decided when the document is
compiled, from the page's settings and from measuring the tables, never
from where anything was laid out:

- `"auto"`: the first of these steps that every table passes. The *home*
  page is the page as the document sets it where the wrapper is placed;
  the *flipped* page is the home page turned (`page(flipped: true)`),
  used only where its text is wider than the home page's (so a document
  whose page is already landscape never turns a table's page).

  1.  The home page, every topic column a column (or the layout given):
      the table *fits* (no column narrower than the longest word of its
      values or of its header, no heading line narrower than the longest
      word in it, and no topic value too tall for the page), and it is
      no more than `limit` times as tall as it would be on the flipped
      page. A table that is not narrowed (nothing in it wraps) passes
      the last test without being measured. And where every table fits
      but one is over that limit, the tables still stay when together
      they are no taller than the home page's text: a table that fits
      one page is not turned for wrapping, as a turned page starts and
      ends its tables on pages of their own. "Together" is the tables'
      heights on the home page and what is written around them inside
      the wrapper (captions, footnotes, the space between them), against
      the page's whole text height, wherever on a page the tables fall.
      The record says so (`one-page: true`).

  2.  The flipped page, every topic column a column, where the table
      fits.

  3.  The home page, with the fewest outer topic columns in the heading
      line with which every table fits (with `topic_layout = "auto"`).
      All the tables take that same form.

  4.  The same on the flipped page.

  5.  The last resort: the flipped page where there is one, with every
      topic column that can be in the heading line in it, and nothing
      refused: a column or a heading line too narrow for its words lets
      them run over, and a topic column that has to stay a column is
      written with plain spanning cells and no checks or page-break
      repeats.

- `"portrait"` or `"landscape"`: the tables are on a page of that
  orientation (the home page or the flipped page, whichever it is, where
  the page can be turned), in the first form, from every topic column a
  column on, in which every table fits there; otherwise in the last
  resort's form on that page. Only the orientation is given; the form is
  still found by measuring. The step recorded is 1 or 3 on the home
  page, 2 or 4 on the flipped one, and 5 for the last resort.

A page of automatic size in a direction (`width: auto` or
`height: auto`) grows with its content that way, so it is never turned,
a table on a page of automatic width is never too narrow, and one on a
page of automatic height is never too tall: the steps that can still be
decided are taken on the home page (1, then 3, then the last resort,
without the wrap limit), and the record's orientation is `"auto"`. So is
it with `"portrait"` or `"landscape"` there: such a page is never
turned, the tables take the first form that fits on it, and the record
says `"auto"`.

`page$limit` (flattened as `page_limit`) is the wrap limit of step 1.
Its default (`NA`) is the ratio of the heights of the text on the home
page and on the flipped page (about 1.4 on US letter with margins of an
inch: (11 - 2) / (8.5 - 2)), so that by default a table stays on the
home page unless the flipped page would need fewer pages for it. A
larger limit favors the home page, a smaller one the flipped page.

The heights and the column widths the decision is made from are worked
out as Typst lays the table out: each column's width without bounds is
measured once (its column header in the header's row of a table and its
body cells in a body row of a table, so that rules of the document for
tables and for that row apply), the widths Typst then gives the columns
in the page's width are worked out from them as Typst works them out,
and the table's height is measured at those widths (only the one
wrapping column, where one column wraps and the others are one line).
Under Typst 0.14.2 and 0.15.1 these are the whole table measured, to
0.001pt, also under rules of the document for tables and for the column
header's row (bold, smaller, larger text). Under such a rule the words
of a topic column's values are measured as the body shows them, by the
decision and by the table's own check of a column too narrow alike (one
definition), so a form the decision takes is never refused because of
the rule.

A table whose widths cannot be worked out is measured whole instead,
which is exact and slower: one with a `widths` value, or in a document
with a `column-gutter` or `row-gutter` for tables or with insets that
are not lengths. A raw cell that is a `table.cell` of its own is read as
its body when it only styles itself (`fill`, `stroke`, `align`). One
that sets something that can change its size (an inset) is also read as
its body, as a lower bound: its table, a plain table too, is decided
from what can be read of it, so a table too wide even so moves on
through the steps, and what cannot be known is taken to fit. One that
spans rows or columns leaves the others' columns unknown: its table fits
where none of its topic columns is a column (as the `"auto"` topic
layout takes such a table), nothing more of it being checked. The record
of such tables says `none` for whether they overrun: not checked.

Each wrapper says what it decided, in one element of metadata that shows
nothing (`query(<topictable-page>)` in Typst): the layout asked for, the
step taken, whether step 1 was taken by the one-page rule although a
table was over the wrap limit (`one-page`), the orientation, and for
each table its caption, its form and whether it overruns (only the last
resort lets a column or a heading line overrun).

A PDF/UA-1 document with turned pages compiles under Typst 0.14.2 and
0.15.1; it has not been checked with a validator.

## Examples

``` r
t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")), caption = "First")
t2 <- topic_table(data.frame(x = 3:4, y = c("c", "d")), caption = "Second")
head(topic_table_page_open(list(t1, t2), labels = c("tbl-1", "tbl-2")))
#> [1] "#let topictable-page-side(margin, name, width, height) = {"                                                       
#> [2] "  if type(margin) == dictionary {"                                                                                
#> [3] "    let axis = if name in (\"left\", \"right\") { \"x\" } else { \"y\" }"                                         
#> [4] "    let other = if name == \"left\" { \"inside\" } else if name == \"right\" { \"outside\" } else { none }"       
#> [5] "    let fallback = margin.at(axis, default: margin.at(\"rest\", default: auto))"                                  
#> [6] "    margin = margin.at(name, default: if other == none { fallback } else { margin.at(other, default: fallback) })"
topic_table_page_slot(1)
#> [1] "#metadata(0)<topictable-page-slot>"
topic_table_page_close()
#> [1] "]"
```
