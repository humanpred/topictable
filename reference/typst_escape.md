# Escape Typst/Pandoc-markdown-significant characters

Backslash-escapes every character that starts a construct of Typst
markup or Pandoc markdown – `` * _ # @ $ < > \ ` [ ] / = - + ~ ' " ^ ``
– a leading colon (`:` after optional spaces/tabs, so a caption starting
`:::` or `: ` does not open/close a Quarto div or start a table
caption), and a period that is next to another one or ends a word (the
`...` of an ellipsis, and the `1.` of a numbered list), so that a text
renders as the characters it is made of: a `//` does not start a comment
that swallows the rest of a cell, a leading `-` is not a bullet, `-1.5`
keeps its hyphen-minus, `m^2^` is not superscript, and quotes stay
straight.

\[ \]: R:%20

## Usage

``` r
typst_escape(x)
```

## Arguments

- x:

  A character vector.

## Value

`x` with each special character backslash-escaped, and each line end
made a space.

## Details

Whitespace is the exception: Typst markup, like markdown, shows a run of
spaces as one space. A line end, with the spaces and line ends around
it, is written as one space as well, so that a blank line in a text is
not a paragraph break, which would end the bold text of a column header
or of a heading line in the middle (an "unclosed delimiter" to Typst).

The same escapes work where the text is embedded in surrounding
Quarto/Pandoc markdown (such as captions) or handed to Typst source
directly. Verified against Quarto 1.9.37 + Typst 0.14.2 and Quarto
1.10.20 + Typst 0.15.1.

## Examples

``` r
typst_escape(c("a*b_c", "1. item", "wait...", "a\n\nb"))
#> [1] "a\\*b\\_c"     "1\\. item"     "wait\\.\\.\\." "a b"          
```
