# Cell gutter options

Creates a validated `"topictable_options_gutter"` object describing
spacing between table columns and rows. Standalone calls default both
options to `NA` (unset / inherit).

## Usage

``` r
topictable_options_gutter(
  ...,
  column = NULL,
  row = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- column:

  Spacing between columns: `NA` (default: `NA`), a single non-negative
  finite number in `pt`, or a non-negative length string with unit `pt`,
  `mm`, `cm`, `in`, or `em`.

- row:

  Spacing between rows: `NA` (default: `NA`), a single non-negative
  finite number in `pt`, or a non-negative length string with unit `pt`,
  `mm`, `cm`, `in`, or `em`.

- .base:

  Optional base `"topictable_options_gutter"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_gutter", "topictable_options_group")`.

## Examples

``` r
topictable_options_gutter(column = 4, row = 2)
#> <topictable_options_gutter> (2 set)
#>   column: "4pt"
#>   row: "2pt"
#> # Use print(x, all = TRUE) to show all options.
```
