# Column header options

Creates a validated `"topictable_options_header"` object controlling the
table's column header row and leading row-header columns
(`header_cols`).

## Usage

``` r
topictable_options_header(
  ...,
  repeating = TRUE,
  font = NULL,
  fill = NULL,
  align = NULL,
  inset = NULL,
  rule = NULL,
  column = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened child options such as `font_face`, `fill_color`,
  `rule_width`, or `column_rule_width`.

- repeating:

  Whether the column header repeats at the top of each page (default:
  `TRUE`).

- font:

  Header font options: a
  [`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md)
  object, a named list, or `NA` for slot defaults (`bold = TRUE`, other
  fields `NA`).

- fill:

  Header fill options (`stripe` disallowed): a
  [`topictable_options_fill()`](https://humanpred.github.io/topictable/reference/topictable_options_fill.md)
  object, a named list, a color shorthand, or `NA` for slot defaults
  (`color = NA`).

- align:

  Header alignment options (`numeric` and `other` disallowed): a
  [`topictable_options_align()`](https://humanpred.github.io/topictable/reference/topictable_options_align.md)
  object, a named list, a horizontal alignment shorthand, or `NA` for
  slot defaults (all `NA`).

- inset:

  Header cell padding options: a
  [`topictable_options_inset()`](https://humanpred.github.io/topictable/reference/topictable_options_inset.md)
  object, a named list, a length/vector shorthand, or `NA` for slot
  defaults (all `NA`).

- rule:

  Horizontal rule below the column header: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for slot
  defaults (`show = TRUE`, other fields `NA`).

- column:

  Row-header column styling (`header_cols`): a
  [`topictable_options_column()`](https://humanpred.github.io/topictable/reference/topictable_options_column.md)
  object, a named list, or `NA` for slot defaults (`rule$show = TRUE`,
  other fields `NA`).

- .base:

  Optional base `"topictable_options_header"` object or named list.

- .disallowed:

  Character vector of option or subgroup names disallowed in this group
  (default: `character(0)`).

## Value

An object of class
`c("topictable_options_header", "topictable_options_group")`.

## Examples

``` r
topictable_options_header()
#> <topictable_options_header> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_header(fill = "grey95", column_rule_width = 1)
#> <topictable_options_header> (2 modified)
#>   fill:
#>     color: "#f2f2f2ff" ("grey95") (default: NA)
#>   column:
#>     rule:
#>       width: "1pt" (default: NA)
#> # Use print(x, all = TRUE) to show all options.
```
