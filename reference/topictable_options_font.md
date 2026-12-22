# Font styling options

Creates a validated `"topictable_options_font"` object describing text
typography for a table or table section. Standalone calls default every
option to `NA` (unset / inherit) so a font theme can be reused across
table-wide, header, column, and heading slots without overwriting slot
defaults such as bold column headers.

## Usage

``` r
topictable_options_font(
  ...,
  face = NULL,
  size = NULL,
  color = NULL,
  bold = NULL,
  italic = NULL,
  .base = NULL,
  .disallowed = character(0)
)
```

## Arguments

- ...:

  Additional named options; unknown names raise a
  `topictable_error_options` error.

- face:

  Font family name(s): `NA` (default: `NA`), or a non-empty character
  vector of non-blank font family names (fallback order).

- size:

  Font size: `NA` (default: `NA`), a single positive finite number
  interpreted in `pt` (for example `9.5` becomes `"9.5pt"`), or a
  positive length string with unit `pt`, `mm`, `cm`, `in`, or `em`.

- color:

  Text color: `NA` (default: `NA`), a color string accepted by
  [`topictable_color()`](https://humanpred.github.io/topictable/reference/topictable_color.md),
  or a `"topictable_color"` object.

- bold:

  Bold weight: `NA` (default: `NA`), `TRUE`, or `FALSE`.

- italic:

  Italic style: `NA` (default: `NA`), `TRUE`, or `FALSE`.

- .base:

  Optional base `"topictable_options_font"` object or named list whose
  settings are inherited before applying explicit arguments.

- .disallowed:

  Character vector of option names disallowed in this group (default:
  `character(0)`).

## Value

An object of class
`c("topictable_options_font", "topictable_options_group")`.

## Examples

``` r
topictable_options_font(face = "Arial", size = 9)
#> <topictable_options_font> (2 set)
#>   face: "Arial"
#>   size: "9pt"
#> # Use print(x, all = TRUE) to show all options.
topictable_options_font(bold = TRUE, color = "#1f2937")
#> <topictable_options_font> (2 set)
#>   color: "#1f2937ff"
#>   bold: TRUE
#> # Use print(x, all = TRUE) to show all options.
```
