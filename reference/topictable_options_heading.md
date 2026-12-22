# Topic heading-line options

Creates a validated `"topictable_options_heading"` object controlling
topic values displayed as full-width heading lines
(`topic$layout = "header"` or mixed layouts).

## Usage

``` r
topictable_options_heading(
  ...,
  repeating = TRUE,
  sep = ", ",
  font = NULL,
  fill = NULL,
  align = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened child options such as `font_italic`, `fill_color`, or
  `align_horizontal`.

- repeating:

  Whether the active topic heading line repeats at the top of
  continuation pages (default: `TRUE`).

- sep:

  Non-blank separator joining multiple topic columns in a heading line
  (default: `", "`).

- font:

  Heading-line font options: a
  [`topictable_options_font()`](https://humanpred.github.io/topictable/reference/topictable_options_font.md)
  object, a named list, or `NA` for slot defaults (`bold = TRUE`, other
  fields `NA`).

- fill:

  Heading-line fill options (`stripe` disallowed): a
  [`topictable_options_fill()`](https://humanpred.github.io/topictable/reference/topictable_options_fill.md)
  object, a named list, a color shorthand, or `NA` for slot defaults
  (`color = NA`).

- align:

  Heading-line alignment options (`numeric`, `other`, and `vertical`
  disallowed): a
  [`topictable_options_align()`](https://humanpred.github.io/topictable/reference/topictable_options_align.md)
  object, a named list, a horizontal alignment shorthand, or `NA` for
  slot defaults (`horizontal = "left"`).

- .base:

  Optional base `"topictable_options_heading"` object or named list.

- .disallowed:

  Character vector of option or subgroup names disallowed in this group
  (default: `character(0)`).

## Value

An object of class
`c("topictable_options_heading", "topictable_options_group")`.

## Examples

``` r
topictable_options_heading()
#> <topictable_options_heading> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_heading(sep = " | ", fill = "grey95")
#> <topictable_options_heading> (2 modified)
#>   sep: " | " (default: ", ")
#>   fill:
#>     color: "#f2f2f2ff" ("grey95") (default: NA)
#> # Use print(x, all = TRUE) to show all options.
```
