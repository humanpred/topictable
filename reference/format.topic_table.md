# Format, print, and knit a `topic_table`

Convert a
[`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
object to Typst source lines
([`format()`](https://rdrr.io/r/base/format.html)), a single Typst
source string
([`as.character()`](https://rdrr.io/r/base/character.html)), print the
Typst source ([`print()`](https://rdrr.io/r/base/print.html)), or emit a
fenced `{=typst}` raw block for Quarto/knitr (`knit_print()`).

## Usage

``` r
# S3 method for class 'topic_table'
format(x, ...)

# S3 method for class 'topic_table'
as.character(x, ...)

# S3 method for class 'topic_table'
print(x, ...)

# S3 method for class 'topic_table'
knit_print(x, ...)
```

## Arguments

- x:

  A `topic_table` object.

- ...:

  Unused; present for S3 method compatibility.

## Value

- [`format()`](https://rdrr.io/r/base/format.html) returns a character
  vector of Typst source lines.

- [`as.character()`](https://rdrr.io/r/base/character.html) returns a
  single string of Typst source lines joined with `"\n"`.

- [`print()`](https://rdrr.io/r/base/print.html) writes the formatted
  lines with [`cat()`](https://rdrr.io/r/base/cat.html) and returns `x`
  invisibly.

- `knit_print()` returns a
  [`knitr::asis_output()`](https://rdrr.io/pkg/knitr/man/asis_output.html)
  object containing the fenced `{=typst}` raw block.

## Examples

``` r
tbl <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
format(tbl)
#> [1] "#table("                                                                   
#> [2] "  columns: 2,"                                                             
#> [3] "  align: (right, left,),"                                                  
#> [4] "  stroke: none,"                                                           
#> [5] "  table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),"
#> [6] "  [1], [a],"                                                               
#> [7] "  [2], [b],"                                                               
#> [8] "  table.hline(),"                                                          
#> [9] ")"                                                                         
as.character(tbl)
#> [1] "#table(\n  columns: 2,\n  align: (right, left,),\n  stroke: none,\n  table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),\n  [1], [a],\n  [2], [b],\n  table.hline(),\n)"
print(tbl)
#> #table(
#>   columns: 2,
#>   align: (right, left,),
#>   stroke: none,
#>   table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),
#>   [1], [a],
#>   [2], [b],
#>   table.hline(),
#> )
```
