# Resolve per-column Typst table alignment

Resolve per-column Typst table alignment

## Usage

``` r
resolve_typst_align(x, align = NULL)
```

## Arguments

- x:

  A data.frame (the data columns only, i.e. with any `topic_cols`
  already removed).

- align:

  `NULL` to use the default (numeric columns right-aligned, everything
  else left), or the `align` argument: a character vector of
  `"left"`/`"right"`/`"center"`, either named by column or unnamed in
  column order. Unlike `widths`, a named `align` may omit data columns
  (omitted columns take the default), while unknown, duplicate, blank,
  or `NA` names are refused.

## Value

A character vector of Typst alignment keywords, one per column of `x`.
