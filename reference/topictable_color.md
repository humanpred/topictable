# Create and validate a table color

Validates a color specification and normalizes it to a canonical
9-character lowercase `#rrggbbaa` hex string of class
`"topictable_color"`. Accepts R named colors
([`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html)),
Typst named colors, `#RGB` / `#RGBA` / `#RRGGBB` / `#RRGGBBAA` hex
strings, Typst `luma()` grayscale strings, or an existing
`"topictable_color"` object. `NULL` and `NA` return `NULL` (unset /
inherit).

## Usage

``` r
topictable_color(x, alpha = NULL, palette = c("auto", "r", "typst"))
```

## Arguments

- x:

  A single color string, a `"topictable_color"` object, or `NULL` / `NA`
  for unset. Accepted string formats:

  - Hex strings: `#RGB`, `#RGBA`, `#RRGGBB`, or `#RRGGBBAA`
    (case-insensitive).

  - Typst grayscale: `luma(<0..255>)` (integer) or `luma(<0..100>%)`
    (numeric percentage).

  - Named colors from
    [`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html)
    and/or Typst's built-in palette, matched case-insensitively
    according to `palette`.

- alpha:

  Optional opacity override: `NULL` or `NA` to preserve the input's
  opacity (opaque when unspecified), or a single finite number in
  `[0, 1]`.

- palette:

  Which named-color palette to consult: `"auto"` (default: R colors
  first, then Typst-only names), `"r"`
  ([`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html)
  only), or `"typst"` (Typst's 18 named colors only).

## Value

An object of class `"topictable_color"` (a single lowercase `#rrggbbaa`
string with the original input recorded in its `"input"` attribute), or
`NULL` when `x` is `NULL` or `NA`.

## Details

For the color names that exist in both R
([`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html)) and
Typst with different definitions (`"gray"`, `"navy"`, `"blue"`,
`"purple"`, `"maroon"`, `"red"`, `"orange"`, `"yellow"`, `"green"`),
`palette = "auto"` (the default) resolves R's palette first and falls
back to Typst-only names (`"silver"`, `"aqua"`, `"teal"`, `"eastern"`,
`"fuchsia"`, `"olive"`, `"lime"`). Use `palette = "typst"` to resolve
named colors against Typst's 18-color palette, or `palette = "r"` to
restrict named colors to
[`grDevices::colors()`](https://rdrr.io/r/grDevices/colors.html).

## Examples

``` r
topictable_color("steelblue")
#> #4682b4ff ("steelblue")
topictable_color("steelblue", alpha = 0.15)
#> #4682b426 ("steelblue")
topictable_color("#1f2937")
#> #1f2937ff
topictable_color("luma(50%)")
#> #808080ff ("luma(50%)")
topictable_color("blue", palette = "typst")
#> #0074d9ff ("blue")
topictable_color(NULL)
#> NULL
```
