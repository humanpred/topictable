# Format, print, and convert a `topictable_color`

Convert a
[`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md)
object to its lowercase `#rrggbbaa` hex string
([`as.character()`](https://rdrr.io/r/base/character.html)), format it
for display ([`format()`](https://rdrr.io/r/base/format.html)), or print
it ([`print()`](https://rdrr.io/r/base/print.html)).

## Usage

``` r
# S3 method for class 'topictable_color'
as.character(x, ...)

# S3 method for class 'topictable_color'
format(x, ...)

# S3 method for class 'topictable_color'
print(x, ...)
```

## Arguments

- x:

  A `"topictable_color"` object.

- ...:

  Unused; present for S3 method compatibility.

## Value

- [`as.character()`](https://rdrr.io/r/base/character.html) returns the
  bare 9-character `#rrggbbaa` string.

- [`format()`](https://rdrr.io/r/base/format.html) returns a display
  string showing `#rrggbbaa` (and the original name or `luma()`
  expression when constructed from one).

- [`print()`](https://rdrr.io/r/base/print.html) writes the formatted
  string with [`cat()`](https://rdrr.io/r/base/cat.html) and returns `x`
  invisibly.

## Examples

``` r
col <- topictable_color("steelblue")
as.character(col)
#> [1] "#4682b4ff"
format(col)
#> [1] "#4682b4ff (\"steelblue\")"
print(col)
#> #4682b4ff ("steelblue")
```
