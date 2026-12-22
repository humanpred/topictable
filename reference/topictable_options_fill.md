# Fill styling options

Creates a validated `"topictable_options_fill"` object describing
background fill and alternating row striping. Standalone calls default
every option to `NA` (unset / inherit). When mounted in a section where
`stripe` is disallowed (such as `header`, `header$column`,
`topic$column`, or `topic$heading`), a pre-built
`"topictable_options_fill"` object can still be reused directly and its
`stripe` value is ignored, while explicitly setting `stripe` raises an
error.

## Usage

``` r
topictable_options_fill(
  ...,
  color = NULL,
  stripe = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- color:

  Background fill color: `NA` (default: `NA`), a color string accepted
  by
  [`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md),
  or a `"topictable_color"` object.

- stripe:

  Alternating body-row fill color: `NA` (default: `NA`), a color string
  accepted by
  [`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md),
  or a `"topictable_color"` object. Allowed only on table-wide `fill`.
  In a topic table, striping fills only data cells; a topic column's
  spanning cell covers rows from both stripes and stays unfilled unless
  `topic$column$fill` (`topic_column_fill`) is set.

- .base:

  Optional base `"topictable_options_fill"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_fill", "topictable_options_group")`.

## Details

When mounted in a fill slot, a single color string or
`"topictable_color"` object (for example `header_fill = "grey95"`) may
be passed as a shorthand for `topictable_options_fill(color = ...)`.

## Examples

``` r
topictable_options_fill(color = "white", stripe = "grey95")
#> <topictable_options_fill> (2 set)
#>   color: "#ffffffff" ("white")
#>   stripe: "#f2f2f2ff" ("grey95")
#> # Use print(x, all = TRUE) to show all options.
topictable_options_fill(color = topictable_color("steelblue", alpha = 0.1))
#> <topictable_options_fill> (1 set)
#>   color: "#4682b41a" ("steelblue")
#> # Use print(x, all = TRUE) to show all options.
```
