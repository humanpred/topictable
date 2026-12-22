# Quarto table figure options

Creates a validated `"topictable_options_figure"` object controlling the
Typst figure rules emitted for Quarto table floats.

## Usage

``` r
topictable_options_figure(
  ...,
  breakable = TRUE,
  caption_sticky = TRUE,
  caption_position = "top",
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- breakable:

  Whether table figures are allowed to break across pages (default:
  `TRUE`).

- caption_sticky:

  Whether table captions stay attached to the first rows of the table
  across page breaks (default: `TRUE`).

- caption_position:

  Caption placement selector: `"top"` (default) or `"bottom"`.

- .base:

  Optional base `"topictable_options_figure"` object or named list.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_figure", "topictable_options_group")`.

## Examples

``` r
topictable_options_figure()
#> <topictable_options_figure> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_figure(caption_position = "bottom")
#> <topictable_options_figure> (1 modified)
#>   caption_position: "bottom" (default: "top")
#> # Use print(x, all = TRUE) to show all options.
```
