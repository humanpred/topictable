# Options: styling topic tables

## The default

With no options,
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
writes a three-rule table (a top rule, a rule below the repeating bold
header, and a closing rule), turns off cell grid lines (`stroke: none`),
aligns numeric columns right and other columns left, and adds
`"(continued)"` marks when a topic group continues onto a new page.
[`format()`](https://rdrr.io/r/base/format.html) returns the full Typst
source (helper definitions plus the `table(...)` call); the excerpts
below show the lines each option affects.

``` r

library(topictable)

d <- data.frame(
  Subject = rep(c("S01", "S02", "S03"), each = 2),
  Visit = rep(c("Day 1", "Day 2"), times = 3),
  Value = c(1.2, 3.4, -0.5, 2.1, 4.0, NA)
)

tt <- topic_table(d, "Subject")
```

``` typst
#let topictable-topic-continued = [ (continued)]
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => head(level + 1, topictable-topic-heads.at(level))),
    [*Visit*], [*Value*],
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
```

## One option in `...`

Pass single changes directly to
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
in `...`. Flattened names route by subgroup prefix — such as
`header_font_bold` and `topic_rule_width` — and rule slots accept a
logical shorthand (`topic_rule = TRUE` sets `topic_rule_show = TRUE`,
with a default `0.5pt` stroke). Numeric lengths are interpreted in
points.

``` r

tt_rule <- topic_table(d, "Subject", topic_rule = TRUE)

tt_flat <- topic_table(
  d, "Subject",
  topic_rule = TRUE,
  topic_rule_width = 0.75,
  header_font_bold = FALSE
)
```

``` typst
cells.push(if start <= form { table.hline(y: number + group, stroke: 0.75pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.75pt) })
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => head(level + 1, topictable-topic-heads.at(level))),
    [#text(weight: "regular")[Visit]], [#text(weight: "regular")[Value]],
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
```

## An options object

Use
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
to build a validated theme once and reuse it across tables via
`options =`, or derive a variant with
[`update()`](https://rdrr.io/r/stats/update.html). Printing an options
object shows only the options that differ from defaults (use
`print(opts, all = TRUE)` to inspect the entire tree).

``` r

opts <- topictable_options(font_size = 9, header_fill = "grey90")
opts
```

    <topictable_options> (2 modified)
      font:
        size: "9pt" (default: NA)
      header:
        fill:
          color: "#e5e5e5ff" ("grey90") (default: NA)
    # Use print(x, all = TRUE) to show all options.

``` r

tt1 <- topic_table(d, "Subject", options = opts)
tt2 <- topic_table(d[1:4, ], "Subject", options = opts)

opts_compact <- update(opts, font_size = 8, topic_rule = TRUE)
opts_compact
```

    <topictable_options> (3 modified)
      font:
        size: "8pt" (default: NA)
      header:
        fill:
          color: "#e5e5e5ff" ("grey90") (default: NA)
      topic:
        rule:
          show: TRUE (default: FALSE)
    # Use print(x, all = TRUE) to show all options.

``` typst
#set text(size: 9pt)
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => table.cell(fill: rgb("#e5e5e5ff"), head(level + 1, topictable-topic-heads.at(level)))),
    table.cell(fill: rgb("#e5e5e5ff"), [*Visit*]), table.cell(fill: rgb("#e5e5e5ff"), [*Value*]),
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
```

`NA` is the only “none”: it clears an option that can be unset, or
resets a whole group to its defaults. `NULL` is an option not given, so
it changes nothing.

``` r

update(opts, header_fill = NA)
```

    <topictable_options> (1 modified)
      font:
        size: "9pt" (default: NA)
    # Use print(x, all = TRUE) to show all options.

``` r

identical(update(opts, header_fill = NULL), opts)
```

    [1] TRUE

## Option groups

Leaf groups —
[`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md),
[`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md),
and
[`topictable_options_fill()`](https://humanpred.github.io/topictable/reference/topictable_options_fill.md)
— leave the fields you don’t set unset, so you can define a style once
and mount it in several places without overwriting slot defaults (such
as bold headers or visible frame rules). When the same option is set at
more than one level, the outermost setting wins: below,
`header_font_size = 10` overrides the `9pt` size from `house_font`
inside `header`.

``` r

house_font <- topictable_options_font(face = "Arial", size = 9)
thin_rule <- topictable_options_rule(width = 0.5, color = "grey60")
house_fill <- topictable_options_fill(color = "white", stripe = "grey95")

grouped_opts <- topictable_options(
  font = house_font,
  fill = house_fill,
  frame = topictable_options_frame(top = thin_rule, bottom = thin_rule),
  header = topictable_options_header(font = house_font, fill = house_fill, rule = thin_rule),
  header_font_size = 10
)
grouped_opts
```

    <topictable_options> (13 modified)
      frame:
        top:
          width: "0.5pt" (default: NA)
          color: "#999999ff" ("grey60") (default: NA)
        bottom:
          width: "0.5pt" (default: NA)
          color: "#999999ff" ("grey60") (default: NA)
      font:
        face: "Arial" (default: NA)
        size: "9pt" (default: NA)
      fill:
        color: "#ffffffff" ("white") (default: NA)
        stripe: "#f2f2f2ff" ("grey95") (default: NA)
      header:
        font:
          face: "Arial" (default: NA)
          size: "10pt" (default: NA)
        fill:
          color: "#ffffffff" ("white") (default: NA)
        rule:
          width: "0.5pt" (default: NA)
          color: "#999999ff" ("grey60") (default: NA)
    # Use print(x, all = TRUE) to show all options.

``` r

tt_grouped <- topic_table(d, "Subject", options = grouped_opts)
```

``` typst
#set text(font: "Arial", size: 9pt)
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  fill: rgb("#ffffffff"),
  table.header(
    repeat: true,
    table.hline(stroke: (thickness: 0.5pt, paint: rgb("#999999ff"))),
    ..range(form, 1).map(level => table.cell(fill: rgb("#ffffffff"), head(level + 1, topictable-topic-heads.at(level)))),
    table.cell(fill: rgb("#ffffffff"), [#text(font: "Arial", size: 10pt, weight: "bold")[Visit]]), table.cell(fill: rgb("#ffffffff"), [#text(font: "Arial", size: 10pt, weight: "bold")[Value]]),
    table.hline(stroke: (thickness: 0.5pt, paint: rgb("#999999ff"))),
  ),
  ..cells,
  table.hline(stroke: (thickness: 0.5pt, paint: rgb("#999999ff"))),
)
```

## Colors

Any color option accepts R color names
([`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html)), hex
strings (`#RGB`, `#RGBA`, `#RRGGBB`, `#RRGGBBAA`), Typst `luma()`
grayscale strings, or a
[`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md)
object (which also supports `alpha` and `palette`). When a color name
exists in both R and Typst with different values (such as `"blue"`), R’s
name takes precedence under the default `palette = "auto"`; pass
`palette = "typst"` for Typst’s palette.

``` r

topictable_color("blue")
```

    #0000ffff ("blue")

``` r

topictable_color("blue", palette = "typst")
```

    #0074d9ff ("blue")

``` r

topictable_color("steelblue", alpha = 0.15)
```

    #4682b426 ("steelblue")

``` r

topictable_color("#1f2937")
```

    #1f2937ff

``` r

tt_color <- topic_table(
  d, "Subject",
  rule_color = "#1f2937",
  header_fill = topictable_color("steelblue", alpha = 0.15),
  fill_stripe = "grey95"
)
```

``` typst
table.cell(fill: rgb("#f2f2f2ff"), cell)
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(stroke: (paint: rgb("#1f2937ff"))),
    ..range(form, 1).map(level => table.cell(fill: rgb("#4682b426"), head(level + 1, topictable-topic-heads.at(level)))),
    table.cell(fill: rgb("#4682b426"), [*Visit*]), table.cell(fill: rgb("#4682b426"), [*Value*]),
    table.hline(stroke: (paint: rgb("#1f2937ff"))),
  ),
  ..cells,
  table.hline(stroke: (paint: rgb("#1f2937ff"))),
)
```

## `.base` and `.disallowed`

Every option constructor accepts `.base` to inherit settings from an
existing options object or from a plain named list before applying
explicit arguments. A plain list passed to `.base` is coerced through
the group’s `as_topictable_options*()` generic first, so it is validated
and behaves identically to an options object.

``` r

base_list <- list(font_face = "Arial", font_size = 9, topic_rule = TRUE)
topictable_options(.base = base_list, font_size = 10)
```

    <topictable_options> (3 modified)
      font:
        face: "Arial" (default: NA)
        size: "10pt" (default: NA)
      topic:
        rule:
          show: TRUE (default: FALSE)
    # Use print(x, all = TRUE) to show all options.

The `.disallowed` argument names fields or subgroups that cannot be set
explicitly in a group (raising a `topictable_error_disallowed` error),
while any disallowed values inherited via `.base` (object or plain list)
or a reused subgroup object are silently dropped. Built-in slots use
this to forbid `stripe` on `header$fill` and `show` on table-wide
`rule`.

``` r

from_list <- topictable_options_fill(
  .base = list(color = "white", stripe = "grey95"),
  .disallowed = "stripe"
)
from_obj <- topictable_options_fill(
  .base = topictable_options_fill(color = "white", stripe = "grey95"),
  .disallowed = "stripe"
)
identical(from_list, from_obj)
```

    [1] TRUE

``` r

from_list
```

    <topictable_options_fill> (1 set)
      color: "#ffffffff" ("white")
    # Use print(x, all = TRUE) to show all options.

``` r

tryCatch(
  topictable_options(header_fill_stripe = "grey95"),
  error = function(e) conditionMessage(e)
)
```

    [1] "`header_fill_stripe` is not allowed in this option group."

## Precedence and session defaults

Session-wide defaults are stored in `options(topictable.options = ...)`
(as a
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
object or a plain named list), with precedence `...` \> `options =` \>
`options(topictable.options = ...)`. A plain list passed to `options =`
merges onto the session default, whereas a full
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
object replaces it completely; each `topic_table` freezes the options it
was made with, so later session changes do not affect it.

``` r

old_opts <- options(
  topictable.options = topictable_options(font_size = 9, topic_rule = TRUE)
)

tt_sess <- topic_table(
  d, "Subject",
  options = list(font_size = 10),
  topic_rule_width = 0.75
)
tt_sess$options
```

    <topictable_options> (3 modified)
      font:
        size: "10pt" (default: NA)
      topic:
        rule:
          show: TRUE (default: FALSE)
          width: "0.75pt" (default: NA)
    # Use print(x, all = TRUE) to show all options.

``` r

options(old_opts)
tt_sess$options$font$size
```

    [1] "10pt"

## Topic presentation options

The `topic` group controls where topic columns appear (`topic_layout`:
`"column"`, `"header"`, a mixed vector with `"header"` before
`"column"`, or `"auto"`), whether heading lines include column names
(`topic_labels`, `topic_label_sep`), and how missing or empty topic
values display in heading lines (`topic_missing_text`,
`topic_blank_text`). Set `topic_continued = NA` to omit the continuation
mark (`NULL`, like any option not given, keeps the default
`"(continued)"`); `topic_keep_groups = TRUE` keeps fitting groups
together across page breaks, with `topic_keep_groups_min_fill` (in
`[0, 1]`, default `0.5`) setting how full a page must be before a group
moves whole to the next page; the threshold rises for groups further out
(0.75 one level out, then 0.875). Keeping groups together applies only
to topic columns shown as columns.

``` r

d2 <- data.frame(
  Cohort = c("A", "A", "A", "A", NA, ""),
  Subject = c("S01", "S01", "S02", "S02", "S03", "S04"),
  Visit = c("Day 1", "Day 2", "Day 1", "Day 2", "Day 1", "Day 1"),
  Value = c(1.2, 3.4, 2.1, 0.9, 5.0, 4.2)
)

tt_mixed <- topic_table(
  d2, c("Cohort", "Subject"),
  topic_layout = c(Cohort = "header", Subject = "column"),
  topic_labels = TRUE,
  topic_continued = NA,
  topic_missing_text = "Unassigned",
  topic_blank_text = "None"
)

tt_auto <- topic_table(
  d2, c("Cohort", "Subject"),
  topic_layout = "auto",
  topic_keep_groups = TRUE,
  topic_keep_groups_min_fill = 0.75
)
```

``` typst
#let topictable-topic-continued = []
// ...
([Cohort: A], [Cohort: Unassigned], [Cohort: None],),
// ...
let prior-forms = query(selector(<topictable-topic-form>).after(fig.location()).before(here()))
[#metadata((caption: none, asked: ("header", "column",), heading: topictable-topic-names.slice(0, 1), columns: topictable-topic-names.slice(1)))<topictable-topic-form>]
// ... auto layout and group-keeping:
let min-fill = 0.75
let form = topictable-topic-fitting(size.width)
```

## Where options do not apply

Page options (`page_orientation`, `page_limit`) apply to
[`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
and Quarto figure options (`figure_breakable`, `figure_caption_sticky`,
`figure_caption_position`) apply to
[`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md).
Passing `page_*` or `figure_*` directly to
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
raises an error, while passing a shared
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
object via `options =` silently drops them so one object can still be
reused across all three calls.

``` r

tryCatch(
  topic_table(d, "Subject", page_orientation = "landscape"),
  error = function(e) conditionMessage(e)
)
```

    [1] "`page` is not allowed in this option group."

``` r

tryCatch(
  topic_table(d, "Subject", figure_breakable = FALSE),
  error = function(e) conditionMessage(e)
)
```

    [1] "`figure` is not allowed in this option group."

``` r

page_open <- topic_table_page_open(list(tt), page_orientation = "landscape", page_limit = 1.25)
fig_rules <- typst_figure_rules(figure_caption_position = "bottom")
```

``` typst
#topictable-page((topictable-page-member-1,), asked: "landscape", limit: 1.25)[
#show figure.where(kind: "quarto-float-tbl"): set block(breakable: true)
#show figure.caption.where(kind: "quarto-float-tbl", position: bottom): set block(sticky: true)
```

## Methods: grouped data frames and existing tables

[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
also has S3 methods for grouped data frames (`grouped_df`, which takes
`topic_cols` from the grouping variables when omitted) and for existing
`"topic_table"` objects (rebuilding the table from its data with updated
arguments or options).

``` r

d_grouped <- dplyr::group_by(d, Subject)
tt_from_groups <- topic_table(d_grouped, topic_rule = TRUE)
tt_from_groups$topic_cols
```

    [1] "Subject"

``` r

tt_restyled <- topic_table(tt, topic_rule = TRUE, header_fill = "grey90")
tt_restyled$options
```

    <topictable_options> (2 modified)
      header:
        fill:
          color: "#e5e5e5ff" ("grey90") (default: NA)
      topic:
        rule:
          show: TRUE (default: FALSE)
    # Use print(x, all = TRUE) to show all options.

``` typst
cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })
// ...
table(
  columns: (auto,) * (1 - form) + (auto,) * 2,
  align: (left,) * (1 - form) + (left, right,),
  stroke: none,
  table.header(
    repeat: true,
    table.hline(),
    ..range(form, 1).map(level => table.cell(fill: rgb("#e5e5e5ff"), head(level + 1, topictable-topic-heads.at(level)))),
    table.cell(fill: rgb("#e5e5e5ff"), [*Visit*]), table.cell(fill: rgb("#e5e5e5ff"), [*Value*]),
    table.hline(),
  ),
  ..cells,
  table.hline(),
)
```
