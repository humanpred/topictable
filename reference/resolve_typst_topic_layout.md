# Resolve where a table shows each of its topic columns

Resolve where a table shows each of its topic columns

## Usage

``` r
resolve_typst_topic_layout(topic_layout = NULL, topic_cols = character(0))
```

## Arguments

- topic_layout:

  `NULL` (every topic column a column), or the `topic_layout` argument:
  `"column"` or `"header"`, either a single value for all the topic
  columns or one value for each, named by topic column or in their
  order; or `"auto"`, for all the topic columns. The `"header"` columns
  must be the outermost ones; see
  [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md).

- topic_cols:

  The topic columns, outer to inner.

## Value

A character vector with one value for each topic column: `"column"` and
`"header"`, the `"header"` values first, or `"auto"` for every one.
