# Escape text for LaTeX

Escapes the characters that have a meaning in LaTeX, so that a text
renders as the characters it is made of: a `%` does not start a comment,
`--` stays two hyphens, quotes stay straight, and a `[` or `*` at the
start of a table row is not read as an argument of the line end before
it.
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
does this for every cell it writes as LaTeX, except those of `raw_cols`.

## Usage

``` r
latex_escape(x)
```

## Arguments

- x:

  A character vector.

## Value

`x` with each special character escaped, and each line end made a space.

## Details

As in
[`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md),
a line end, with the spaces and line ends around it, is written as one
space. Other characters, such as accented letters and Greek, are left as
they are: whether they can be shown depends on the LaTeX engine and the
font of the document.

## Examples

``` r
latex_escape(c("50% of A&B", "x_1^2", "[1] a--b"))
#> [1] "50\\% of A\\&B"            "x\\_1\\textasciicircum{}2"
#> [3] "{[}1{]} a-{}-b"           
```
