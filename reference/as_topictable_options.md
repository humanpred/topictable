# Coerce a list or options object to `topictable_options`

S3 generic converting `NULL` (defaults), an existing
`"topictable_options"` object (re-validating every leaf and subgroup),
or a plain named list (nested, flattened, or mixed) into a validated
`"topictable_options"` object.

## Usage

``` r
as_topictable_options(x, .base = NULL, ...)
```

## Arguments

- x:

  `NULL`, a `"topictable_options"` object, or a plain named list of
  options (using nested lists, flattened option names, pre-built
  subgroup objects, or a combination).

- .base:

  Optional base `"topictable_options"` object or named list onto which
  `x` is merged when `x` is `NULL` or a plain list. Ignored when `x` is
  already a `"topictable_options"` object.

- ...:

  Additional arguments passed to S3 methods (currently unused).

## Value

A validated object of class
`c("topictable_options", "topictable_options_group")`.

## See also

[`as_topictable_options_rule()`](https://humanpred.github.io/topictable/reference/as_topictable_options_group.md)
for subgroup coercion generics.

## Examples

``` r
as_topictable_options(list(font_face = "Arial", topic_rule = TRUE))
#> <topictable_options> (2 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>   topic:
#>     rule:
#>       show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.
as_topictable_options(list(header = list(column = list(rule = list(width = 1)))))
#> <topictable_options> (1 modified)
#>   header:
#>     column:
#>       rule:
#>         width: "1pt" (default: NA)
#> # Use print(x, all = TRUE) to show all options.

opts <- topictable_options(font_size = 9, topic_rule = TRUE)
identical(as_topictable_options(as.list(opts)), opts)
#> [1] TRUE
```
