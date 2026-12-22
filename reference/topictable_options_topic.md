# Topic column and group options

Creates a validated `"topictable_options_topic"` object controlling
topic layout, continuation marks, group-keeping across page breaks,
topic group rules, topic column styling, and topic heading-line styling.

## Usage

``` r
topictable_options_topic(
  ...,
  layout = "column",
  labels = FALSE,
  label_sep = ": ",
  continued = "(continued)",
  missing_text = "(missing)",
  blank_text = "(blank)",
  keep_groups = TRUE,
  keep_groups_min_fill = 0.5,
  rule = NULL,
  column = NULL,
  heading = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Flattened child options such as `rule_show`, `rule_width`,
  `column_font_italic`, or `heading_fill_color`.

- layout:

  Where each topic column is shown: `"column"` (default), `"header"`,
  `"auto"`, or a character vector of `"header"` and `"column"` values
  (unnamed with `"header"` before `"column"`, or named by topic column).

- labels:

  Whether heading-line values include their column names (default:
  `FALSE`).

- label_sep:

  Non-blank separator between column name and value when `labels = TRUE`
  (default: `": "`).

- continued:

  Continuation mark appended to repeated topic values on later pages: a
  single non-blank string (default: `"(continued)"`), or `NA` for no
  mark.

- missing_text:

  Non-blank display text for missing (`NA` / `NaN`) topic values in
  heading lines (default: `"(missing)"`).

- blank_text:

  Non-blank display text for blank topic values in heading lines
  (default: `"(blank)"`).

- keep_groups:

  Whether to keep topic groups together on a page when feasible
  (default: `TRUE`).

- keep_groups_min_fill:

  Minimum fraction `f` of usable page height (in `[0, 1]`, default:
  `0.5`) already filled before an outer topic group triggers an early
  break to stay together. At outer distance `d >= 1` above the innermost
  spanning topic level, the required filled fraction is `1 - (1 - f)^d`
  (so `f = 0` keeps every fitting outer group together, `f = 1` keeps
  only innermost groups together, and `f = 0.5` requires `0.5`, `0.75`,
  ... at successive outer levels).

- rule:

  Horizontal group divider rule options: a
  [`topictable_options_rule()`](https://humanpred.github.io/topictable/reference/topictable_options_rule.md)
  object, a named list, a logical shorthand for `show`, or `NA` for slot
  defaults (`show = FALSE`, other fields `NA`; when shown, `width`
  inherits table-wide `rule$width` if set, else `"0.5pt"`).

- column:

  Styling for topic columns shown as columns (`rule` disallowed): a
  [`topictable_options_column()`](https://humanpred.github.io/topictable/reference/topictable_options_column.md)
  object, a named list, or `NA` for slot defaults (`font$bold = FALSE`,
  `align$horizontal = "left"`).

- heading:

  Styling for topic heading lines: a
  [`topictable_options_heading()`](https://humanpred.github.io/topictable/reference/topictable_options_heading.md)
  object, a named list, or `NA` for slot defaults (`repeating = TRUE`,
  `sep = ", "`, `font$bold = TRUE`, `align$horizontal = "left"`).

- .base:

  Optional base `"topictable_options_topic"` object or named list.

- .disallowed:

  Character vector of option or subgroup names disallowed in this group
  (default: `character(0)`).

## Value

An object of class
`c("topictable_options_topic", "topictable_options_group")`.

## Examples

``` r
topictable_options_topic()
#> <topictable_options_topic> (all options at default; use print(x, all = TRUE) to show all)
topictable_options_topic(layout = "auto", rule = TRUE, continued = NA)
#> <topictable_options_topic> (3 modified)
#>   layout: "auto" (default: "column")
#>   continued: NA (default: "(continued)")
#>   rule:
#>     show: TRUE (default: FALSE)
#> # Use print(x, all = TRUE) to show all options.
```
