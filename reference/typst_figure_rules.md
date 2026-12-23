# Typst show-set rules for Quarto table figures

Returns the Typst rules for the figures Quarto writes a table in
(`kind: "quarto-float-tbl"`), configured by `figure$breakable`,
`figure$caption_sticky`, and `figure$caption_position`:

## Usage

``` r
typst_figure_rules(options = NULL, ...)
```

## Arguments

- options:

  `NULL` (use the session default from
  `getOption("topictable.options")`, or package defaults), a
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  object, or a plain named list of options.

- ...:

  Flattened option overrides routed like
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  (for example `figure_breakable = FALSE`,
  `figure_caption_sticky = FALSE`,
  `figure_caption_position = "bottom"`), taking precedence over
  `options`. Only figure options apply here; others given in `...` are
  an error, and in `options` they are ignored.

## Value

A named character vector of two Typst source lines, named `breakable`
and `caption_sticky`.

## Details

- `breakable`: controls whether a long table may break across pages
  (`figure$breakable`, default `TRUE`; Typst's `figure` is non-breakable
  by default, verified against Typst 0.14.2 – without `breakable: true`,
  a table taller than one page overlaps itself rather than continuing
  onto the next page).

- `caption_sticky`: controls whether the caption at
  `figure$caption_position` (default `"top"`) stays on the page of the
  table's first rows (`figure$caption_sticky`, default `TRUE`) rather
  than being left alone at the foot of a page. Both are show-set rules,
  so they can be written before every table without exceeding Typst's
  maximum show rule depth.

Emit these rules in their own top-level `{=typst}` block *before* a
Quarto `::: {#tbl-<label>}` div, not inside it: a `#show` rule placed
inside the div ends up nested inside Quarto's `#figure(...)` call, too
late to affect that figure itself.

## Examples

``` r
typst_figure_rules()
#>                                                                                        breakable 
#>                     "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)" 
#>                                                                                   caption_sticky 
#> "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)" 
typst_figure_rules(figure_caption_position = "bottom")
#>                                                                                           breakable 
#>                        "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)" 
#>                                                                                      caption_sticky 
#> "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: true)" 
```
