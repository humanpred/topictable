# Update, format, print, and convert option-group objects

S3 methods shared by
[`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
and all option-group constructors (`"topictable_options_group"`):

## Usage

``` r
# S3 method for class 'topictable_options_group'
update(object, ...)

# S3 method for class 'topictable_options_group'
format(x, all = FALSE, ...)

# S3 method for class 'topictable_options_group'
print(x, all = FALSE, ...)

# S3 method for class 'topictable_options_group'
as.list(x, ...)
```

## Arguments

- object, x:

  A `"topictable_options_group"` object (including
  `"topictable_options"`).

- ...:

  For [`update()`](https://rdrr.io/r/stats/update.html), named option
  overrides (direct or flattened). Unused by
  [`format()`](https://rdrr.io/r/base/format.html),
  [`print()`](https://rdrr.io/r/base/print.html), and
  [`as.list()`](https://rdrr.io/r/base/list.html).

- all:

  Logical scalar (`FALSE` by default). When `TRUE`, display every option
  including unset (`NA`) leaves, marking modified options with `*`.

## Value

- [`update()`](https://rdrr.io/r/stats/update.html) returns an updated
  object of the same option-group class.

- [`format()`](https://rdrr.io/r/base/format.html) returns a character
  vector of display lines.

- [`print()`](https://rdrr.io/r/base/print.html) returns `x` invisibly.

- [`as.list()`](https://rdrr.io/r/base/list.html) returns a plain nested
  named list.

## Details

- [`update()`](https://rdrr.io/r/stats/update.html) returns a new
  validated options object with `...` overrides applied on top of
  `object`.

- [`format()`](https://rdrr.io/r/base/format.html) returns a character
  vector displaying only modified or set options by default
  (`all = FALSE`), or the full option tree (`all = TRUE`).

- [`print()`](https://rdrr.io/r/base/print.html) writes
  `format(x, all = all)` with [`cat()`](https://rdrr.io/r/base/cat.html)
  and returns `x` invisibly.

- [`as.list()`](https://rdrr.io/r/base/list.html) converts an
  option-group object recursively into a plain nested R list. It also
  holds, always as `NULL`, the options its group does not allow (such as
  `header$fill$stripe`).

## Examples

``` r
opts <- topictable_options(font_face = "Arial", topic_rule = TRUE)
print(opts)
#> <topictable_options> (2 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>   topic:
#>     rule:
#>       show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.
update(opts, font_size = 9)
#> <topictable_options> (3 modified)
#>   font:
#>     face: "Arial" (default: NA)
#>     size: "9pt" (default: NA)
#>   topic:
#>     rule:
#>       show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.
as.list(topictable_options_font(face = "Arial"))
#> $face
#> [1] "Arial"
#> 
#> $size
#> NULL
#> 
#> $color
#> NULL
#> 
#> $bold
#> NULL
#> 
#> $italic
#> NULL
#> 
```
