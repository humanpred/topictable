# Alignment options

Creates a validated `"topictable_options_align"` object describing
horizontal and vertical cell alignment. Standalone calls default every
option to `NA` (unset / inherit).

## Usage

``` r
topictable_options_align(
  ...,
  numeric = NULL,
  other = NULL,
  horizontal = NULL,
  vertical = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- numeric:

  Default horizontal alignment for numeric data columns: `NA` (default:
  `NA`), `"left"`, `"center"`, or `"right"`.

- other:

  Default horizontal alignment for non-numeric data columns: `NA`
  (default: `NA`), `"left"`, `"center"`, or `"right"`.

- horizontal:

  Horizontal alignment for a specific table section: `NA` (default:
  `NA`), `"left"`, `"center"`, or `"right"`.

- vertical:

  Vertical alignment: `NA` (default: `NA`), `"top"`, `"middle"`, or
  `"bottom"`.

- .base:

  Optional base `"topictable_options_align"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_align", "topictable_options_group")`.

## Details

When mounted in an alignment slot where `horizontal` is allowed (such as
`header`, `header$column`, `topic$column`, or `topic$heading`), a single
alignment string (for example `header_align = "center"`) may be passed
as a shorthand for `topictable_options_align(horizontal = ...)`.

## Examples

``` r
topictable_options_align(numeric = "right", other = "left")
#> <topictable_options_align> (2 set)
#>   numeric: "right"
#>   other: "left"
#> # Use print(x, all = TRUE) to show all options.
topictable_options_align(horizontal = "center", vertical = "middle")
#> <topictable_options_align> (2 set)
#>   horizontal: "center"
#>   vertical: "middle"
#> # Use print(x, all = TRUE) to show all options.
```
