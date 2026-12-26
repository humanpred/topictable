# Changelog

## topictable 0.0.0.9000

- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  formats a data frame, a grouped data frame, or an existing topic table
  as Typst table source. Column headers repeat on every page, and topic
  columns repeat their group’s value, with a continuation mark, at the
  top of each page the group continues onto.
- Topic columns can be shown at the left of the table, in repeating
  heading lines, as a mix of the two, or as the output chooses from the
  width of the table (`topic_layout`). Groups that fit on a page are
  kept together (`topic_keep_groups`).
- Topic tables can also be written as LaTeX
  (`format(x, output = "latex")`), and are by themselves in documents
  knitted to LaTeX or PDF. The LaTeX package ‘topiclongtable’ that they
  use is included and added to such documents;
  [`topic_table_latex_preamble()`](https://humanpred.github.io/topictable/reference/topic_table_latex_preamble.md)
  returns it for others.
- Topic tables can also be written as HTML
  (`format(x, output = "html")`), and are by themselves in documents
  knitted to HTML. Topic values stay in view while their group scrolls
  by, and `topic_layout = "auto"` follows the width of the window.
- Knitting a topic table to a format it has no output for, such as Word,
  is an error.
- [`latex_escape()`](https://humanpred.github.io/topictable/reference/latex_escape.md)
  and
  [`html_escape()`](https://humanpred.github.io/topictable/reference/html_escape.md)
  escape text so that LaTeX and HTML show it literally.
- [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  and its option-group constructors hold reusable styling for rules,
  fonts, fills, alignment, insets, gutters, headers, topic columns,
  pages and figures. `NA` means none for an option that can be unset,
  and `NULL` always means not given.
- [`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md),
  [`topic_table_page_slot()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
  and
  [`topic_table_page_close()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
  return Typst source that measures one or more tables to choose
  portrait or landscape pages and a shared topic layout.
- [`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md)
  returns the rules that let Quarto’s table figures break across pages.
- [`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md)
  and
  [`typst_escape_df()`](https://humanpred.github.io/topictable/reference/typst_escape_df.md)
  escape text so that Typst shows it literally.
