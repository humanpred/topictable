# Typst show-set rules for Quarto table figures

Returns the Typst rules for the figures Quarto writes a table in
(`kind: "quarto-float-tbl"`, caption at the top):

## Usage

``` r
typst_figure_rules()
```

## Value

A named character vector of two Typst source lines, named `breakable`
and `caption_sticky`.

## Details

- `breakable`: allows a long table to break across pages (Typst's
  `figure` is non-breakable by default, verified against Typst 0.14.2 –
  without this, a table taller than one page overlaps itself rather than
  continuing onto the next page).

- `caption_sticky`: keeps the caption on the page of the table's first
  rows rather than leaving it alone at the foot of a page. Both are
  show-set rules, so they can be written before every table without
  exceeding Typst's maximum show rule depth.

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
```
