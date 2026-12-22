# Page wrapper options

Creates a validated `"topictable_options_page"` object controlling page
orientation and column-width ratio limits used by the page wrapper.

## Usage

``` r
topictable_options_page(
  ...,
  orientation = "auto",
  limit = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- orientation:

  Requested page orientation: `"auto"` (default), `"portrait"`, or
  `"landscape"`.

- limit:

  Optional positive finite numeric threshold for automatic orientation
  selection, or `NA` (default) for automatic behavior.

- .base:

  Optional base `"topictable_options_page"` object or named list.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_page", "topictable_options_group")`.

## Examples

``` r
topictable_options_page()
#> <topictable_options_page> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_page(orientation = "landscape")
#> <topictable_options_page> (1 modified)
#>   orientation: "landscape" (default: "auto")
#> # Use print(x, all = TRUE) to show all options.
```
