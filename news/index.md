# Changelog

## topictable 0.0.0.9000

- Initial extraction of the Typst topic-table writer, escaping helpers,
  and page-orientation wrapper from `tabtibble` into a standalone
  package with the
  [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  API.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now errors with a classed `topictable_error_data_frame` error on data
  frames with duplicate column names or zero columns, and with
  `topictable_error_widths` when `widths` is supplied (including
  `character(0)`) for an all-topic table;
  [`typst_escape_df()`](https://humanpred.github.io/topictable/reference/typst_escape_df.md)
  now iterates by column position so duplicate-named columns are each
  escaped once.
- [`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md)
  now escapes `^` and a leading `:` (after optional spaces or tabs) so
  Pandoc superscripts (`^x^`), fenced divs (`:::`), and table captions
  (`:`) render literally in both Pandoc and Typst.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now groups consecutive `NaN` and `NA` values in a numeric topic column
  into one missing group, and writes blank topic values (such as
  no-break or zero-width spaces) as empty cells so they never produce a
  lone continuation mark.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now handles `table.inset` set to a function or an array without a
  Typst compile error, escapes newlines, carriage returns, and tabs in
  Typst string literals (preventing captions containing newlines and
  backticks from closing `{=typst}` fences), repeats topic values at the
  top of every page column even when rows fill a column, and draws
  repeated heading lines as a single paragraph over a hidden flow copy
  so continuation marks never overlap justified text.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now requires topic groups to be contiguous rather than sorted by
  `topic_cols`: groups may appear in any order without depending on
  locale, and split groups error with class
  `topictable_error_topic_cols_split` (replacing
  `topictable_error_topic_cols_unsorted`) naming the first split group’s
  column(s) and value(s).
- [`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
  now always formats `limit` with `.` regardless of `options(OutDec)`,
  measures body cells inside a table (honoring `#show table:` text
  rules) and falls back to whole-table measurement when
  `table.row-gutter` is set, checks probe width so fixed-width tables
  wider than the home page move to the flipped page or last resort,
  never leaves a fitting home page on step 1 for a flipped page the
  table does not fit, and checks heading-line overruns against the page
  area’s width rather than the data columns’ sum.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now accepts a partial named `align`, falling back to the default
  alignment (numeric columns right, everything else left) for omitted
  data columns, while refusing unknown, duplicate, blank, or `NA` names
  with a classed `topictable_error_align` error; `widths` remains strict
  and requires every data column to be named when named.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  and
  [`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
  now treat only `NULL` and `NA` as “none” for `caption`, `labels`, and
  `topic_continued` (`NA` for no mark, `NULL` for the default
  `"(continued)"`): empty or blank strings are refused with
  `topictable_error_caption`, `topictable_error_labels`, and
  `topictable_error_topic_continued` errors instead of being treated as
  missing, and `labels` vectors and lists accept any atomic `NA` for no
  label.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  gains a `topic_rules` argument (`NULL` or `FALSE` by default): when
  `TRUE`, a horizontal rule (`table.hline()`) is drawn above every row
  after the first that starts a topic group, spanning the full width
  above a heading line or running from the changing topic column to the
  table’s right edge.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now emits topic column values as spanning cells
  (`table.cell(rowspan: n, ...)`) across each group’s rows, keeping
  groups that fit on one page together (`breakable: false`, prioritizing
  inner groups over outer groups that exceed a page) and splitting spans
  that exceed a page at page (or page column) breaks so their values
  repeat with the continuation mark at the top of the next page.
- Placing a topic table inside a cell of another topic table is now
  refused at Typst compile time
  (`"topictable: a topic table cannot be placed inside a cell of another topic table"`);
  a plain Typst table inside a topic table’s cell and a topic table
  inside a plain table’s cell remain supported.
- [`topic_table()`](https://humanpred.github.io/topictable/reference/topic_table.md)
  now claims room for continuation marks exactly when the claimed table
  fits the width it is laid out in (`<= size.width`, with no slack), so
  a table in a captioned figure keeps its marks and a table that fills
  its place exactly now has marks.
