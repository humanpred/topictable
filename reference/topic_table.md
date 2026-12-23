# Create a Typst table with optional repeating topic values

Validates a data frame and its Typst table settings and returns a
`"topic_table"` object. Formatting or knitting the object produces a
`#table(...)` whose column header repeats
(`table.header(repeat: true, ...)`) on every page the table continues
onto. A rule (`table.hline()`) closes the column header, so it repeats
with it under the header on every page, and another ends the table: the
rules frame the data. Without `topic_cols`, this is an ordinary
repeating-header table.

## Usage

``` r
topic_table(x, ...)

# S3 method for class 'data.frame'
topic_table(
  x,
  topic_cols = character(0),
  ...,
  caption = NULL,
  align = NULL,
  widths = NULL,
  header_cols = NULL,
  raw_cols = character(0),
  options = NULL
)

# S3 method for class 'grouped_df'
topic_table(x, topic_cols = NULL, ...)

# S3 method for class 'topic_table'
topic_table(
  x,
  topic_cols = NULL,
  ...,
  caption = NULL,
  align = NULL,
  widths = NULL,
  header_cols = NULL,
  raw_cols = NULL,
  options = NULL
)

# Default S3 method
topic_table(x, ...)
```

## Arguments

- x:

  A `data.frame` (including tibbles and `grouped_df` objects) with a
  distinct name for every column and no matrix or data frame columns, or
  an existing `"topic_table"` object whose arguments and options are to
  be overridden.

- ...:

  For `topic_table.data.frame()` and `topic_table.topic_table()`,
  flattened option overrides routed like
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  (for example `topic_layout = "header"`, `topic_labels = TRUE`,
  `topic_continued = NA`, `topic_rule = TRUE`,
  `topic_keep_groups = FALSE`), taking precedence over `options`.
  Arguments after `...` must be given by their full names. For
  `topic_table.grouped_df()`, additional arguments passed to
  `topic_table.data.frame()`. Unused by `topic_table.default()`.

- topic_cols:

  Character vector of column names (outer to inner) whose values group
  the rows and repeat on each page, or `character(0)` (the default for
  `data.frame`) for an ordinary table. For a `grouped_df`, `NULL` (the
  default) uses the grouping variables from `attr(x, "groups")`, and an
  explicit `topic_cols` overrides them. Rows belonging to each topic
  group (every combination of the first `k` topic columns, outer to
  inner) must be contiguous; groups may appear in any order.

- caption:

  The table's caption (a single string with visible text), or `NULL` or
  `NA` for no caption. Empty or blank strings are refused. It is not
  written with the table (Quarto's crossref wrapper has it); it names
  the table in the compile errors that refuse it and in its
  `<topictable-topic-form>` metadata.

- align:

  `NULL` (numeric data columns right-aligned, everything else left), or
  a character vector of `"left"`, `"right"`, or `"center"` for the data
  columns (the columns not in `topic_cols`), either named by column or
  unnamed in column order. Unlike `widths`, a named `align` may omit
  data columns (omitted columns take the default), while unknown,
  duplicate, blank, or `NA` names are refused.

- widths:

  `NULL` (Typst's automatic column widths), or a character vector of
  Typst track sizes (`"auto"`, a length such as `"3cm"`, `".5in"`, or
  `"40%"`, or a fraction such as `"2fr"`) for the data columns, either
  all named by column or none named, in column order. Unlike `align`, a
  named `widths` must name every data column once (no data column may be
  omitted).

- header_cols:

  `NULL` or `0` (none), or the number of leading data columns that label
  their rows; a vertical rule (`table.vline()`) separates them from the
  other columns.

- raw_cols:

  Character vector of data column names whose cells are already Typst
  markup (for example `"$r^2$"`); they are written as given, not
  escaped, so the caller escapes any literal text in them.

- options:

  `NULL` (use the session default from
  `getOption("topictable.options")`, or package defaults; for an
  existing `"topic_table"`, keep its stored options), a
  [`topictable_options()`](https://humanpred.github.io/topictable/reference/topictable_options.md)
  object (replaces the session/stored options verbatim), or a plain
  named list (deep-merged onto the session/stored options). Presentation
  options such as `topic$layout`, `topic$labels`, `topic$continued`,
  `topic$rule$show`, and `topic$keep_groups` live here and can also be
  passed in flattened form via `...`. The page and figure options are
  not kept with a table:
  [`topic_table_page_open()`](https://humanpred.github.io/topictable/reference/topic_table_page_open.md)
  and
  [`typst_figure_rules()`](https://humanpred.github.io/topictable/reference/typst_figure_rules.md)
  take them; given in `...` here they are an error.

  For an existing `"topic_table"`, the table is made again from its data
  and the `align`, `widths` and `header_cols` it was first given (not
  fields of the object edited since), with the arguments and options of
  this call in their place. A per-column `topic$layout` must match the
  new `topic_cols`: give `topic_layout` with a changed `topic_cols`.

## Value

An object of class `"topic_table"`: a list holding `x`, its resolved
settings, and its frozen `"topictable_options"` object (`options`).

## Details

With `topic_rule = TRUE` (the `topic$rule$show` option), a horizontal
rule (`table.hline()`) is also drawn above every row after the first
that starts a group of a topic column, from that topic column to the
table's right edge (and across the full width, above the heading line,
when the group starts in a topic column shown in the heading line). An
outer topic change therefore draws a rule across all inner columns,
while an inner topic change draws a shorter rule stopping at the edge of
the continuing outer topic column. The first row has no extra rule
because the rule under the column header is already above it.

When `topic_cols` is non-empty, the values of those columns are printed
once for each group of rows that shares them, and again at the top of
each page the group continues onto. The rows of each topic group must be
contiguous (every distinct combination of the first `k` topic columns,
outer to inner, must form a single run of rows, with consecutive `NA`
and `NaN` values forming one missing group); the groups may appear in
any order, and the check does not depend on locale. A topic column is
shown in one of two places, and `topic_layout` says which, for all the
topic columns at once or for each (or leaves it to the table, with
`"auto"`; see below):

- `"column"` (the default) keeps the topic column as a column, at the
  left of the table and left-aligned, as the LaTeX package
  [topiclongtable](https://ctan.org/pkg/topiclongtable) does. A group's
  cell spans its rows (`table.cell(rowspan: n, ...)`) from the group's
  first row down to its last row, splitting at page (or page column)
  breaks so a new span starts at the top of each page the group
  continues onto, showing the value followed by the continuation mark
  ("S001 (continued)") where the mark has room; see below. An outer
  topic's cell spans its inner groups. Where Typst has to narrow a topic
  column, its values wrap, between words (a topic value is not
  hyphenated), over the height of the group's spanning rows rather than
  stretching a single row (when every column is a topic column, the
  innermost topic column keeps one cell per row so every row has a
  marker). A topic value is kept in one piece on one page. The table is
  refused, with a Typst compile error that names the table (by its
  caption) and the column, when a topic value is taller than a page has
  room for, or when a topic column is narrower than the longest word of
  its values: give the table more width, shorten the values, or move
  topic columns to the heading line. The words are measured as the
  table's body shows them, so a rule of the document for the column
  header's row (bold, a larger size) does not change whether a column is
  wide enough for its values; the `"auto"` layout measures them the same
  way. A rule for a body row by its number is not taken into account
  beyond the first: the words are measured as the table's first row
  under the column header shows them (row 1, or row 2 under a heading
  line). So a rule that makes that row's text wider
  (`#show table.cell.where(y: 1): set text(size: 14pt)`) can refuse a
  table whose values fit, or stop an `"auto"` table, and one for another
  row is not checked; style rows by something other than their number,
  or put the topic column in the heading line (a topic column takes no
  `widths` value).

- `"header"` puts the topic column in the heading line: one line above
  the group's rows with the values of all the topic columns that are in
  it, outer to inner, separated by ", " and left-aligned, as a repeating
  header row (`table.header(level = 2, ...)`) spanning the table's
  columns. These topic columns take no width of their own. A value with
  nothing to show is written "(missing)" when it is missing and
  "(blank)" when it is empty, as an empty place in a line says nothing
  (in a column, an empty cell does). Repeated at the top of a page the
  group continues onto, the line ends with the continuation mark, once
  ("Part: A, Subject: S001 (continued)"), where the mark has room; see
  below. A heading line is never left alone at the bottom of a page –
  Typst keeps a `table.header` row with at least the row after it,
  verified against a render long enough to force the break. A heading
  line is never refused, and that is its limit: Typst lays it out like
  any header row, so a word in it wider than the table runs over the
  table's edge, and a line so tall that it leaves no room for a row
  under it on a page runs off the page.

The continuation mark (`topic$continued`, flattened as
`topic_continued`) is `"(continued)"` by default. Supply another single
string with visible text, or `NA` for no mark: a repeated value is then
the value alone. Empty or blank strings are refused. The mark costs a
table nothing: with the mark every row is as tall, and every page holds
the same rows, as without it, and no table is refused because of it.
(The last point below has the one exception to the rows, in a document
with rules for rows by their number.)

- A repeat shows the mark only where that adds no line: where the text
  with the mark takes no more lines, in the width the text has, than the
  text alone. Elsewhere the repeat is the text alone. A topic value with
  nothing to show (missing or empty) has no line for a mark, and its
  repeat in a column is as empty as it is.

- A table with room for its marks gives it to them. Where the table is
  no wider than the place it is written in also when each topic column
  is as wide as its widest marked value, and each heading line has the
  width of its marked text, the columns get those widths, on every page,
  and every repeat has its mark. A table that would have to narrow a
  column for that is laid out as it is without a mark. So is a table
  that gives a column a share of its width (a `widths` value such as
  `"40%"` or `"2fr"`), in which a mark is shown where it happens to fit.
  The room is given to all of a table's marks or to none.

- Whether a table has that room is judged with the column header in its
  row, with every heading line in the row of the first one, and with
  every other cell in the first row under the column header. So a rule
  of the document for the column header's row
  (`#show table.cell.where(y: 0): strong`) is taken as it applies, and a
  rule for a row further down by the row's number (every other row, or
  the last one) is not. That is the limit of the judgment, and what it
  costs depends on what such a rule does to the width of a cell. Where
  the cells are narrower in their rows than they would be in the first
  one, a table with room can go without asking for it, and repeats are
  shown without their mark. Where they are wider, a table can ask for
  room it has not: Typst then narrows its columns as it does those of
  any table wider than its place, and a cell can wrap that does not
  without the mark. Nothing is refused or runs out of the table in
  either case; `topic_continued = NA` keeps the layout from depending on
  it.

Topic columns and the mark cost compile time, and how much depends on
the Typst version, the machine and the table. Of a long listing, a table
with its topic columns as columns has been measured at one and a half to
three times the compile time of the same cells in a plain table, and
with the default mark at two to three times: about 1.6 and 2.2 times
under Typst 0.15.1, and from 1.7 and 2.1 to 2.8 and 3.1 times under
Typst 0.14.2. The mark's part is that a table that asks for room is
measured once more in each of the passes in which Typst lays a document
out. With every topic column in the heading line the table takes about
as long as a plain table, and with the mark one and a half to two times
as long, under either version. A short table differs less.
`topic_continued = NA` avoids the mark's part.

The three forms this gives:

- every topic column a column: `"column"` (the default);

- every topic column in the heading line: `"header"`. The table then
  needs at least one column that is not a topic column;

- the outermost topic columns in the heading line and the others as
  columns, for a table too wide to give every topic column a column: one
  value for each topic column, in their order or named by them, such as
  `c("header", "column")` or `c(Part = "header", Subject = "column")`.
  Only the outermost topic columns can be in the heading line (the
  `"header"` values come first); anything else is an error. Under each
  new heading line the columns' groups start again, and on a page the
  table continues onto both the heading line and the columns' values are
  repeated, each with the mark where it has room.

A table with topic columns shown as columns finds the rows that start a
page from where its rows were laid out. For that it writes one element
of metadata for each of its rows, which shows nothing: it has the label
`<topictable-topic-row>`, and as its value a dictionary of the `table`
it is of (the location the table is written at) and the number of its
`row`. So a document's own `query(metadata)` finds one such element for
each row of each of these tables among its own metadata. A table reads
only the elements of its own rows: a table in a page header, the same
table printed twice, and other metadata with that label do not change
what it repeats.

A heading line repeated at the top of a page finds out that it is a
repeat from a Typst state (`"topictable-topic-line-shown"`), which holds
for each table being laid out the group of its line laid out last; a
table is named there as its rows' markers name it, and removes its entry
after its last row. So the heading lines of another table laid out in
between, such as a table with heading lines in the page header or
footer, do not change which of a table's lines have the mark.

Three places a table with topic columns can be written in have limits of
their own:

- Inside a cell of another topic table, a topic table is not supported
  and stops Typst compilation with the error
  `"topictable: a topic table cannot be placed inside a cell of another topic table"`.
  A plain Typst table (without `topic_cols`) inside a topic table's
  cell, and a topic table inside a plain table's cell, are allowed.

- In a cell of a plain table's column of automatic width, a topic
  table's repeats have no mark: the cell has no width of its own for the
  table to ask room for its marks in, so the table asks for none (see
  above).

- In the page footer, a table with a topic column shown as a column is
  refused as having a value too tall for the page: the room for a value
  is measured from where its cell is down to the page's bottom margin,
  and the footer lies below that margin. Put the topic columns of a
  table in the footer in the heading line (`"header"`).

`"auto"`, for all the topic columns of a table at once, leaves the
choice among those forms to the table, when it is compiled. Every topic
column is a column where the table can be laid out that way; otherwise
the outermost topic column is in the heading line, then the next one
too, until the table can be laid out or every topic column is in the
line. So an `"auto"` table is never refused for a topic column: not for
one narrower than a word of its values, and not for a value taller than
the page. It is the table that the layout of the form it took gives,
with the same mark, labels and widths.

- The form is found from the widths Typst gives the table's columns in
  the place the table is written in, so the same table can take another
  form on a wider page, and each table of a document finds its own.

- Where a form has heading lines, it is tried with its tallest line and
  its tallest value together, whichever groups they belong to. So a
  table can have one topic column more in the heading line than it
  strictly needed, and never one fewer.

- A table whose every column is a topic column keeps the innermost one a
  column, and can still be refused for it. A table with a raw column
  whose cells are `table.cell`s of their own cannot be read cell by
  cell, and puts every topic column in the heading line.

- The heading line's own limit, above, remains.

- `"auto"` for some topic columns with another layout for others is an
  error.

- Finding the form costs compile time: a long listing takes about a
  fifth longer with `"auto"` than with the layout it ends in, and about
  a third longer where two forms had to be tried first (measured under
  Typst 0.14.2 and 0.15.1).

Every table with topic columns says which form it has in one element of
metadata, which shows nothing and which a program can ask for
(`query(<topictable-topic-form>)` in Typst): a dictionary of the table's
`caption` (`none` without one), the layout `asked` for, and the names of
the topic columns in the `heading` line and of those shown as `columns`.
The table's label is not in it: the table is not given its label (Quarto
writes the label, with the figure around the table), so two tables with
the same caption, or without one, are told apart by their order in the
document.

Cell text is escaped (see
[`typst_escape()`](https://humanpred.github.io/topictable/reference/typst_escape.md)),
so a cell shows the characters of its text, and column names, in the
column header and in the heading line, are escaped like cell text. A
number is the exception: in a cell of a numeric column
([`is.numeric()`](https://rdrr.io/r/base/numeric.html), the columns that
are right-aligned by default), the `-` of the number's sign and of its
exponent is written as the minus sign, U+2212. That goes by the column's
type, not by how a text reads: the `-` of a column of text, of a factor,
of a date or a date-time, of a column name and of the continuation mark
stays a hyphen-minus. A numeric topic column is a numeric column, and
its values have the minus sign in their column and in the heading line.

Each cell is written as [`format()`](https://rdrr.io/r/base/format.html)
shows its value alone, so numbers in a column can differ in their number
of decimals and large or small ones can be in scientific notation. Give
a column that is already text (from
[`formatC()`](https://rdrr.io/r/base/formatc.html), for example) for
control over this, with `align` to keep it right-aligned. Date-times are
formatted as a column, so all of them show a time when any does.

## Examples

``` r
d <- data.frame(
  Subject = c("S01", "S01", "S02"),
  Time = c(0, 1, 0),
  Value = c(1.2, 3.4, 5.6)
)
tbl <- topic_table(d, topic_cols = "Subject")
head(format(tbl))
#> [1] "#let topictable-topic-continued = [ (continued)]"                                                       
#> [2] "#let topictable-topic-room(width, body, mark) = ("                                                      
#> [3] "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt"             
#> [4] ")"                                                                                                      
#> [5] "#let topictable-topic-plain(..cell) = cell.pos().last()"                                                
#> [6] "#let topictable-topic-word-width(words, cell: false) = if cell { measure(stack(..words)).width } else {"
```
