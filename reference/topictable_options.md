# Create a complete `topictable` options tree

Constructs and validates a `"topictable_options"` object containing all
presentation, styling, topic, page, and figure options for a table.
Options may be supplied either as nested option-group objects (such as
[`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md)
or
[`topictable_options_header()`](https://humanpred.github.io/topictable/reference/topictable_options_header.md)),
as plain named lists, as scalar shorthands (such as `topic_rule = TRUE`
or `header_fill = "grey95"`), or as flattened underscore-separated names
in `...` (such as `header_column_rule_width = 1`).

## Usage

``` r
topictable_options(
  ...,
  na_text = NULL,
  minus_sign = TRUE,
  rule = NULL,
  frame = NULL,
  grid = NULL,
  font = NULL,
  fill = NULL,
  align = NULL,
  inset = NULL,
  gutter = NULL,
  header = NULL,
  topic = NULL,
  page = NULL,
  figure = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened options routed by subgroup prefix (for example
  `font_face = "Arial"`, `topic_rule = TRUE`,
  `header_column_rule_width = 1`). Placed first so option names are
  matched exactly without partial matching.

- na_text:

  Display text for `NA` body cells: `NA` (default: `NA`, empty cell), or
  a single non-blank string.

- minus_sign:

  Whether to replace hyphen-minus (`"-"`) with the Unicode minus sign in
  numeric columns (default: `TRUE`).

- rule:

  Table-wide default rule styling (`show` disallowed): a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, or `NA` for defaults (`style = "solid"`,
  `width = NA`, `color = NA`).

- frame:

  Top and bottom frame rules: a
  [`topictable_options_frame()`](https://humanpred.github.io/topictable/reference/topictable_options_frame.md)
  object, a named list, or `NA` for defaults (`top$show = TRUE`,
  `bottom$show = TRUE`).

- grid:

  Cell grid stroke rules: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for
  defaults (`show = FALSE`).

- font:

  Table-wide font options: a
  [`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md)
  object, a named list, or `NA` for defaults (all `NA`, inherit from
  document).

- fill:

  Table-wide background fill and row striping: a
  [`topictable_options_fill()`](https://humanpred.github.io/topictable/reference/topictable_options_fill.md)
  object, a named list, a color shorthand, or `NA` for defaults
  (`color = NA`, `stripe = NA`). In a topic table, `stripe` fills only
  data cells; spanning topic-column cells stay unfilled unless
  `topic_column_fill` is set.

- align:

  Table-wide alignment (`horizontal` disallowed): a
  [`topictable_options_align()`](https://humanpred.github.io/topictable/reference/topictable_options_align.md)
  object, a named list, or `NA` for defaults (`numeric = "right"`,
  `other = "left"`, `vertical = NA`).

- inset:

  Table-wide cell padding: a
  [`topictable_options_inset()`](https://humanpred.github.io/topictable/reference/topictable_options_inset.md)
  object, a named list, a length/vector shorthand, or `NA` for defaults
  (all `NA`).

- gutter:

  Table-wide column and row gutter spacing: a
  [`topictable_options_gutter()`](https://humanpred.github.io/topictable/reference/topictable_options_gutter.md)
  object, a named list, or `NA` for defaults (`column = NA`,
  `row = NA`).

- header:

  Column header and row-header column options: a
  [`topictable_options_header()`](https://humanpred.github.io/topictable/reference/topictable_options_header.md)
  object, a named list, or `NA` for defaults (`repeating = TRUE`,
  `font$bold = TRUE`, `rule$show = TRUE`, `column$rule$show = TRUE`).

- topic:

  Topic column, heading-line, rule, and group-keeping options: a
  [`topictable_options_topic()`](https://humanpred.github.io/topictable/reference/topictable_options_topic.md)
  object, a named list, or `NA` for defaults (`layout = "column"`,
  `labels = FALSE`, `label_sep = ": "`, `continued = "(continued)"`,
  `missing_text = "(missing)"`, `blank_text = "(blank)"`,
  `keep_groups = TRUE`, `keep_groups_min_fill = 0.5`,
  `rule$show = FALSE`, `column$font$bold = FALSE`,
  `column$align$horizontal = "left"`, `heading$repeating = TRUE`,
  `heading$sep = ", "`, `heading$font$bold = TRUE`,
  `heading$align$horizontal = "left"`). When `rule$show` is `TRUE`,
  `rule$width` inherits table-wide `rule$width` if set, else `"0.5pt"`.

- page:

  Page orientation wrapper options: a
  [`topictable_options_page()`](https://humanpred.github.io/topictable/reference/topictable_options_page.md)
  object, a named list, or `NA` for defaults (`orientation = "auto"`,
  `limit = NA`).

- figure:

  Quarto figure rule options: a
  [`topictable_options_figure()`](https://humanpred.github.io/topictable/reference/topictable_options_figure.md)
  object, a named list, or `NA` for defaults (`breakable = TRUE`,
  `caption_sticky = TRUE`, `caption_position = "top"`).

- .base:

  Optional base `"topictable_options"` object or named list whose values
  are inherited before applying explicit arguments. Disallowed options
  present in `.base` are ignored.

- .disallowed:

  Character vector of root option or subgroup names disallowed in this
  call (default: `character(0)`).

## Value

An object of class
`c("topictable_options", "topictable_options_group")`.

## Details

When the same option is specified at multiple levels (for example inside
a nested group object and again as a flattened argument in an outer
call), the outermost call always wins. `NA` is the only "none": passing
`NA` for a leaf that can be unset sets it to none (unset / inherit, or
no mark for `topic_continued`), and passing `NA` for a subgroup (such as
`header_font = NA` or `header = NA`) resets that subgroup to its slot
defaults (for example, `header_font = NA` restores
`header$font$bold = TRUE` and clears the other header font fields). A
leaf that always has a value (a flag, a choice, or a text such as
`topic_label_sep`) refuses `NA`. `NULL` is an option not given: it keeps
the value from `.base` or the default, exactly as if the argument were
left out. To restore a single leaf to its default without resetting
sibling leaves in its group, pass its default value explicitly (for
example `header_font_bold = TRUE`).

Session-wide defaults can be configured with
`options(topictable.options = topictable_options(...))` (or a plain
named list).

## Examples

``` r
topictable_options()
#> <topictable_options> (all options at default; use print(x, all = TRUE) to show all)
topictable_options(font_face = "Arial", font_size = 9, topic_rule = TRUE)
#> <topictable_options> (3 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "9pt" (default: NA)
#>   topic:
#>     rule:
#>       show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.

house <- topictable_options(
  font = topictable_options_font(face = "Arial", size = 9.5),
  header_font_face = "Arial",
  header_font_bold = FALSE,
  header_fill = "grey95",
  header_column_rule_width = 1
)
update(house, font_size = 8.5, topic_rule = TRUE)
#> <topictable_options> (7 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "8.5pt" (default: NA)
#>   header:
#>     font:
#>       face: "Arial" (default: NA)
#>       bold: FALSE (default: TRUE)
#>     fill:
#>       color: "#f2f2f2ff" ("grey95") (default: NA)
#>     column:
#>       rule:
#>         width: "1pt" (default: NA)
#>   topic:
#>     rule:
#>       show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.

# Clear a single leaf with NA (unset / inherit):
update(house, header_font_bold = NA)
#> <topictable_options> (6 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "9.5pt" (default: NA)
#>   header:
#>     font:
#>       face: "Arial" (default: NA)
#>       bold: NA (default: TRUE)
#>     fill:
#>       color: "#f2f2f2ff" ("grey95") (default: NA)
#>     column:
#>       rule:
#>         width: "1pt" (default: NA)
#> # Use print(x, all = TRUE) to show all options.

# Reset a whole subgroup back to its slot defaults:
update(house, header_font = NA)
#> <topictable_options> (4 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "9.5pt" (default: NA)
#>   header:
#>     fill:
#>       color: "#f2f2f2ff" ("grey95") (default: NA)
#>     column:
#>       rule:
#>         width: "1pt" (default: NA)
#> # Use print(x, all = TRUE) to show all options.

# Restore one leaf to its default without resetting sibling leaves:
update(house, header_font_bold = TRUE)
#> <topictable_options> (5 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "9.5pt" (default: NA)
#>   header:
#>     font:
#>       face: "Arial" (default: NA)
#>     fill:
#>       color: "#f2f2f2ff" ("grey95") (default: NA)
#>     column:
#>       rule:
#>         width: "1pt" (default: NA)
#> # Use print(x, all = TRUE) to show all options.
```
