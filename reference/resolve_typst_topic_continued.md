# Resolve the mark that follows a topic value repeated on a later page

Resolve the mark that follows a topic value repeated on a later page

## Usage

``` r
resolve_typst_topic_continued(topic_continued = NULL)
```

## Arguments

- topic_continued:

  `NULL` (the default mark, `"(continued)"`), `NA` for no mark, or a
  single string with visible text. Empty or blank strings are refused.

## Value

The mark, escaped for Typst, or `""` for none.
