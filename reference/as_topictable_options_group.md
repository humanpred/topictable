# Coerce a list or object to a `topictable` option group

S3 generics converting `NULL` (group defaults), an existing object of
the target option-group class (re-validated), or a plain named list
(nested, flattened, or mixed) into the corresponding
`"topictable_options_group"` object.

## Usage

``` r
as_topictable_options_rule(x, ...)

as_topictable_options_font(x, ...)

as_topictable_options_fill(x, ...)

as_topictable_options_align(x, ...)

as_topictable_options_inset(x, ...)

as_topictable_options_gutter(x, ...)

as_topictable_options_frame(x, ...)

as_topictable_options_column(x, ...)

as_topictable_options_header(x, ...)

as_topictable_options_heading(x, ...)

as_topictable_options_topic(x, ...)

as_topictable_options_page(x, ...)

as_topictable_options_figure(x, ...)
```

## Arguments

- x:

  `NULL`, an existing option-group object of the matching class, or a
  plain named list of options (nested, flattened, or mixed).

- ...:

  Additional arguments passed to S3 methods (currently unused).

## Value

A validated option-group object of the matching class inheriting from
`"topictable_options_group"`.

## Details

Coercion builds and validates every field of the target group without
applying top-level `.disallowed` exclusions (exclusions belong to the
slot where a group is mounted, not to the group itself). Plain-list
`.base` arguments passed to option constructors are coerced through the
matching `as_topictable_options_*()` generic first, so invalid values
always error before any mount-level exclusions drop disallowed fields.

## See also

[`as_topictable_options()`](https://humanpred.github.io/topictable/reference/as_topictable_options.md)
for the root options tree.

## Examples

``` r
as_topictable_options_font(list(face = "Arial", size = 9))
#> <topictable_options_font> (2 set)
#>   face: "Arial"
#>   size: "9pt"
#> # Use print(x, all = TRUE) to show all options.
as_topictable_options_fill(list(color = "white", stripe = "grey95"))
#> <topictable_options_fill> (2 set)
#>   color: "#ffffffff" ("white")
#>   stripe: "#f2f2f2ff" ("grey95")
#> # Use print(x, all = TRUE) to show all options.
as_topictable_options_rule(NULL)
#> <topictable_options_rule> (all options at default; use print(x, all = TRUE) to show all)

f <- topictable_options_font(face = "Arial", size = 9)
identical(as_topictable_options_font(as.list(f)), f)
#> [1] TRUE
```
