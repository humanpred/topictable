# Special column styling options

Creates a validated `"topictable_options_column"` object describing
styling for row-header columns (`header$column`, for `header_cols`) or
topic columns (`topic$column`). In `fill`, `stripe` is disallowed; in
`align`, `numeric` and `other` are disallowed.

## Usage

``` r
topictable_options_column(
  ...,
  rule = NULL,
  font = NULL,
  fill = NULL,
  align = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened child options such as `rule_width`, `font_bold`,
  `fill_color`, or `align_vertical`.

- rule:

  Vertical separator rule options: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for slot
  defaults (all `NA` standalone; `show = TRUE` inside `header$column`;
  disallowed inside `topic$column`).

- font:

  Font options: a
  [`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md)
  object, a named list, or `NA` for slot defaults (all `NA` standalone;
  `bold = FALSE` inside `topic$column`).

- fill:

  Fill options (`stripe` disallowed): a
  [`topictable_options_fill()`](https://humanpred.github.io/topictable/reference/topictable_options_fill.md)
  object, a named list, a color shorthand, or `NA` for slot defaults
  (all `NA`).

- align:

  Alignment options (`numeric` and `other` disallowed): a
  [`topictable_options_align()`](https://humanpred.github.io/topictable/reference/topictable_options_align.md)
  object, a named list, a horizontal alignment shorthand, or `NA` for
  slot defaults (all `NA` standalone; `horizontal = "left"` inside
  `topic$column`).

- .base:

  Optional base `"topictable_options_column"` object or named list.

- .disallowed:

  Character vector of subgroup names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_column", "topictable_options_group")`.

## Examples

``` r
topictable_options_column(font_bold = TRUE, rule_width = 1)
#> <topictable_options_column> (2 modified)
#>   rule:
#>     width: "1pt" (default: NA)
#>   font:
#>     bold: TRUE (default: NA)
#> # Use print(x, all = TRUE) to show all options.
```
