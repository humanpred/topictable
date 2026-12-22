# Resolve per-column Typst table alignment

Resolve per-column Typst table alignment

## Usage

``` r
resolve_typst_align(
  x,
  align = NULL,
  numeric = "right",
  other = "left",
  header_cols = 0L,
  header_col_align = NULL
)
```

## Arguments

- x:

  A data.frame (the data columns only, i.e. with any `topic_cols`
  already removed).

- align:

  `NULL` to use the defaults (`numeric` for numeric columns, `other` for
  non-numeric columns, and `header_col_align` for leading `header_cols`
  columns when set), or the `align` argument: a character vector of
  `"left"`/`"right"`/`"center"`, either named by column or unnamed in
  column order. Unlike `widths`, a named `align` may omit data columns
  (omitted columns take the default), while unknown, duplicate, blank,
  or `NA` names are refused.

- numeric:

  Default horizontal alignment for numeric columns (`NULL` maps to
  `"auto"`).

- other:

  Default horizontal alignment for non-numeric columns (`NULL` maps to
  `"auto"`).

- header_cols:

  Integer count of leading row-header data columns.

- header_col_align:

  Optional default horizontal alignment for leading `header_cols`
  columns (`NULL` keeps `numeric`/`other`).

## Value

A character vector of Typst alignment keywords, one per column of `x`.
