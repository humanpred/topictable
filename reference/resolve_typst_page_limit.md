# Resolve the wrap limit of a page wrapper

Resolve the wrap limit of a page wrapper

## Usage

``` r
resolve_typst_page_limit(limit = NULL)
```

## Arguments

- limit:

  `NULL` (the default: the ratio of the heights of the text area of the
  page as it is and of the page flipped), or a single positive, finite
  number. See
  [`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md).

## Value

The limit as Typst source: `auto`, or the number.
