# Table frame rule options

Creates a validated `"topictable_options_frame"` object controlling the
top and bottom horizontal rules framing a table.

## Usage

``` r
topictable_options_frame(
  ...,
  top = NULL,
  bottom = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened child options such as `top_width`, `top_color`,
  `bottom_show`, or `bottom_style`.

- top:

  Top rule options: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for slot
  defaults (`show = TRUE`, other fields `NA`).

- bottom:

  Bottom rule options: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for slot
  defaults (`show = TRUE`, other fields `NA`).

- .base:

  Optional base `"topictable_options_frame"` object or named list.

- .disallowed:

  Character vector of subgroup names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_frame", "topictable_options_group")`.

## Examples

``` r
topictable_options_frame()
#> <topictable_options_frame> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_frame(top_width = 1.2, bottom = FALSE)
#> <topictable_options_frame> (2 modified)
#>   top:
#>     width: "1.2pt" (default: NA)
#>   bottom:
#>     show: FALSE (default: TRUE)
#> # Use print(x, all = TRUE) to show all options.
```
