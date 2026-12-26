# Escape text for HTML

Escapes the characters that have a meaning in HTML, so that a text
renders as the characters it is made of.
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
does this for every cell it writes as HTML, except those of `raw_cols`.

## Usage

``` r
html_escape(x)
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
space.

## Examples

``` r
html_escape(c("AUC < 5 & Cmax > 2", "<b>not bold</b>"))
#> [1] "AUC &lt; 5 &amp; Cmax &gt; 2" "&lt;b&gt;not bold&lt;/b&gt;" 
```
