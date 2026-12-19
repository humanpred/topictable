# Escape character and factor columns of a data frame for Typst

Applies
[`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md)
to every character column and to the levels of every factor column of a
data frame. Other columns are left as they are. (Note that
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
escapes each cell's text after formatting it instead, as a number has a
`-` and a date two.)

## Usage

``` r
typst_escape_df(x)
```

## Arguments

- x:

  A data.frame.

## Value

`x` with its character and factor columns escaped for Typst.

## Examples

``` r
d <- data.frame(chr = "a*b", fct = factor("a_b"), num = 1.5)
typst_escape_df(d)
#>     chr   fct num
#> 1 a\\*b a\\_b 1.5
```
