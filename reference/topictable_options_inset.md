# Cell inset (padding) options

Creates a validated `"topictable_options_inset"` object describing cell
padding on all sides, horizontally/vertically, or per edge. Standalone
calls default every option to `NA` (unset / inherit).

## Usage

``` r
topictable_options_inset(
  ...,
  all = NULL,
  x = NULL,
  y = NULL,
  top = NULL,
  bottom = NULL,
  left = NULL,
  right = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- all:

  Uniform padding on all sides: `NA` (default: `NA`), a single
  non-negative finite number in `pt`, or a non-negative length string
  with unit `pt`, `mm`, `cm`, `in`, or `em`.

- x:

  Horizontal padding (`left` and `right`): `NA` (default: `NA`), or a
  non-negative length.

- y:

  Vertical padding (`top` and `bottom`): `NA` (default: `NA`), or a
  non-negative length.

- top:

  Top padding: `NA` (default: `NA`), or a non-negative length.

- bottom:

  Bottom padding: `NA` (default: `NA`), or a non-negative length.

- left:

  Left padding: `NA` (default: `NA`), or a non-negative length.

- right:

  Right padding: `NA` (default: `NA`), or a non-negative length.

- .base:

  Optional base `"topictable_options_inset"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_inset", "topictable_options_group")`.

## Details

When mounted in an inset slot (`inset` or `header$inset`), a single
unnamed length (for example `inset = 4` or `inset = "4pt"`) coerces to
`all`, and a named vector (for example `inset = c(x = 6, y = 3)`)
coerces to the matching inset sides.

## Examples

``` r
topictable_options_inset(all = 4)
#> <topictable_options_inset> (1 set)
#>   all: "4pt"
#> # Use print(x, all = TRUE) to show all options.
topictable_options_inset(x = 6, y = "3pt")
#> <topictable_options_inset> (2 set)
#>   x: "6pt"
#>   y: "3pt"
#> # Use print(x, all = TRUE) to show all options.
```
