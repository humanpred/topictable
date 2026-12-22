# Rule styling options

Creates a validated `"topictable_options_rule"` object describing a
table rule (horizontal line, vertical line, or cell grid stroke).
Standalone calls default every option to `NA` (unset / inherit) so the
object can be reused across slots (`frame`, `header`, `topic`, `grid`,
and table-wide `rule`) without overwriting slot-specific defaults.

## Usage

``` r
topictable_options_rule(
  ...,
  show = NULL,
  width = NULL,
  color = NULL,
  style = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- show:

  Whether to draw the rule: `NA` (default: `NA`, unset / inherit),
  `TRUE`, or `FALSE`.

- width:

  Rule thickness: `NA` (default: `NA`), a single positive finite number
  interpreted in `pt` (for example `0.5` becomes `"0.5pt"`), or a
  positive length string with unit `pt`, `mm`, `cm`, `in`, or `em`.

- color:

  Rule color: `NA` (default: `NA`), a color string accepted by
  [`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md),
  or a `"topictable_color"` object.

- style:

  Line dash style: `NA` (default: `NA`), `"solid"`, `"dashed"`, or
  `"dotted"`.

- .base:

  Optional base `"topictable_options_rule"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`). Explicit values (`NA` included) for disallowed names
  raise a `topictable_error_disallowed` error; values inherited through
  `.base` are ignored.

## Value

An object of class
`c("topictable_options_rule", "topictable_options_group")`.

## Details

When mounted in a rule slot where `show` is allowed, a single logical
value (for example `topic_rule = TRUE` or `frame_top = FALSE`) may be
passed as a shorthand for `topictable_options_rule(show = ...)`.

## Examples

``` r
topictable_options_rule(width = 0.5, color = "grey60")
#> <topictable_options_rule> (2 set)
#>   width: "0.5pt"
#>   color: "#999999ff" ("grey60")
#> # Use print(x, all = TRUE) to show all options.
topictable_options_rule(show = TRUE, style = "dashed")
#> <topictable_options_rule> (2 set)
#>   show: TRUE
#>   style: "dashed"
#> # Use print(x, all = TRUE) to show all options.
```
