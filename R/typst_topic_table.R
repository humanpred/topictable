# The "typst" backend: a hand-written raw Typst `#table(...)` (no new
# dependency). A `topic_cols` group's values are printed once for the group
# and again at the top of each page the group continues onto, each topic
# column in one of two places, both verified against Typst 0.14.2 and
# 0.15.1:
#
# * "column" reproduces LaTeX's TopicLongTable: the topic column stays a
#   column at the left of the table, and each group's cell spans its rows
#   (`table.cell(rowspan: n, ...)`), splitting at page (or page column)
#   breaks so a new span starts at the top of each page the group continues
#   onto. Typst has no table element that does this, so the table finds the
#   rows that start a page, from where its rows were laid out, and splits
#   the spans there (see `.typst_topic_column_defs()`).
# * "header" writes the value in the heading line above the group's rows, a
#   `table.header(level: 2, ...)` row, which Typst repeats under the column
#   header (see `.typst_topic_line_defs()` for how a repeat is marked).

# The continuation mark, in two steps that keep it from ever costing a table
# height or a refusal:
#
# * Whether a repeat shows the mark is decided where the repeat is drawn,
#   out of the flow (`topictable-topic-room`): it does when the text with the
#   mark is no taller, at the width the cell has, than the text alone, which
#   is what the cell has in the flow. A mark follows its text after a space,
#   so a mark that does not fit the text's last line takes a line of its own
#   and is left out; it is never squeezed in over the next column.
# * Whether the columns are wide enough for that is the table's own choice,
#   made once (`.typst_topic_call()`): where the table with room for every
#   mark is no wider than the place it is written in, a topic column asks
#   for the width of its widest marked value and a heading line for that of
#   its marked text, each with a block of that width and no height
#   (`topictable-topic-claim`, `topictable-topic-line-claim`). A table that
#   would have to narrow a column for it asks for nothing, and is then laid
#   out exactly as it is without a mark.
#
# Neither step reads where anything was laid out, so neither can keep the
# layout from converging (see `.typst_topic_column_defs()`).

# What every table with topic columns has: the definition of the
# continuation mark and of the test for showing it, which the functions of
# the topic columns and of the heading line both use; the function that
# stands in for one of those where the table has no use for it, or is only
# measured (`topictable-topic-plain`: a cell, a header cell or a heading
# line as its body alone); the names of the topic columns, outer to inner,
# for the error messages and for what the table says of its form; the
# width of the longest of some words as a cell of the table's body shows
# them (`topictable-topic-word-width`); and the nesting guard
# (`topictable-topic-guard`), which emits a `<topictable-topic-nested>`
# marker and wraps the table's body in a scoped `show` rule so any topic
# table placed inside a cell of another topic table panics immediately
# without an introspection loop and without affecting tables in page
# headers or footers; and `topictable-topic-group-ends`, which computes, for
# every row and topic level, the exclusive end row index of the group.
#
# That width is the one definition of "the longest word of a topic
# column's values" for every check of it: the check that refuses a column
# too narrow (`topictable-topic-narrow`), the probe of the "auto" layout and
# the page wrapper's decision (see `.typst_page_member()`). Outside a table
# the words are measured in the first row under the column header of a
# table of one column (with an empty column header, and no inset), so that a
# rule of the document for the cells of a table, or for that row, applies to
# them as it applies to the values, and a rule for the column header's row
# does not; inside a cell of the first row (`cell: true`), where those rules
# already apply, as they stand there.
#
# @param continued The escaped continuation mark, or `""` for none. It
#   follows a repeated value after a space.
# @param topic_cols The names of the topic columns, outer to inner.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_shared_defs <- function(continued, topic_cols) {
  c(
    sprintf("#let topictable-topic-continued = [%s]", if (nzchar(continued)) paste0(" ", continued) else ""),
    "#let topictable-topic-room(width, body, mark) = (",
    "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
    ")",
    "#let topictable-topic-plain(..cell) = cell.pos().last()",
    "#let topictable-topic-word-width(words, cell: false) = if cell { measure(stack(..words)).width } else {",
    "  measure(table(",
    "    columns: 1, inset: 0pt, table.header(table.cell(inset: 0pt)[]), table.cell(inset: 0pt, stack(..words)),",
    "  )).width",
    "}",
    sprintf("#let topictable-topic-names = %s", .typst_array(.typst_string(topic_cols))),
    "#let topictable-topic-guard(body) = {",
    "  [#metadata(none)<topictable-topic-nested>]",
    "  show <topictable-topic-nested>: it => panic(\"topictable: a topic table cannot be placed inside a cell of another topic table\")",
    "  body",
    "}",
    "#let topictable-topic-group-ends(rows, n-topic) = {",
    "  let n = rows.len()",
    "  let next-group = (n,) * n-topic",
    "  let group-ends = (none,) * n",
    "  for i in range(n).rev() {",
    "    group-ends.at(i) = next-group",
    "    let s = rows.at(i).at(0)",
    "    for level in range(s - 1, n-topic) { next-group.at(level) = i }",
    "  }",
    "  group-ends",
    "}"
  )
}

# Escape inline Typst markup text that is never placed at the start of a line
# (such as `topic$label_sep` or `topic$heading$sep`), reusing `typst_escape()`
# without escaping a leading colon.
#
# @param x A character vector.
# @returns `x` escaped for inline Typst markup.
# @keywords internal
.typst_escape_inline <- function(x) {
  escaped <- typst_escape(paste0("a", x))
  substr(escaped, 2L, nchar(escaped))
}

# Resolve a rule slot's Typst stroke argument against the table-wide default
# rule (and an optional fallback width such as `"0.5pt"` for `grid$show = TRUE`
# or `topic$rule$show = TRUE`). Returns `NULL` when every resolved stroke
# property is at Typst's default (no explicit width, no explicit color, solid
# style), a bare length when only width is set with solid style, or a Typst
# stroke dictionary otherwise.
#
# @param slot_rule A `"topictable_options_rule"` object for the specific slot.
# @param default_rule The table-wide `"topictable_options_rule"` (`opts$rule`).
# @param default_width Optional fallback width string when neither `slot_rule`
#   nor `default_rule` specifies a width.
# @returns `NULL` or a single Typst stroke expression string.
# @keywords internal
.typst_stroke <- function(slot_rule, default_rule, default_width = NULL) {
  w <- if (!is.null(slot_rule$width)) {
    slot_rule$width
  } else if (!is.null(default_rule$width)) {
    default_rule$width
  } else {
    default_width
  }
  col <- if (!is.null(slot_rule$color)) slot_rule$color else default_rule$color
  st <- if (!is.null(slot_rule$style)) {
    slot_rule$style
  } else if (!is.null(default_rule$style)) {
    default_rule$style
  } else {
    "solid"
  }
  if (is.null(w) && is.null(col) && identical(st, "solid")) {
    return(NULL)
  }
  if (!is.null(w) && is.null(col) && identical(st, "solid")) {
    return(w)
  }
  parts <- c(
    if (!is.null(w)) sprintf("thickness: %s", w),
    if (!is.null(col)) sprintf("paint: %s", .typst_color(col)),
    if (!identical(st, "solid")) sprintf("dash: %s", .typst_string(st))
  )
  sprintf("(%s)", paste(parts, collapse = ", "))
}

# Build a `table.hline(...)` Typst expression from optional extra arguments
# (such as `y:` / `start:`) and an optional resolved stroke expression.
#
# @param stroke `NULL` or a Typst stroke expression from `.typst_stroke()`.
# @param extra Character vector of leading named arguments.
# @returns A single Typst `table.hline(...)` string.
# @keywords internal
.typst_hline <- function(stroke = NULL, extra = character(0)) {
  args <- c(extra, if (!is.null(stroke)) sprintf("stroke: %s", stroke))
  sprintf("table.hline(%s)", paste(args, collapse = ", "))
}

# Build a `table.vline(...)` Typst expression at column index expression `x`
# with an optional resolved stroke expression.
#
# @param x Typst expression for the vertical rule's column position.
# @param stroke `NULL` or a Typst stroke expression from `.typst_stroke()`.
# @returns A single Typst `table.vline(...)` string.
# @keywords internal
.typst_vline <- function(x, stroke = NULL) {
  args <- c(sprintf("x: %s", x), if (!is.null(stroke)) sprintf("stroke: %s", stroke))
  sprintf("table.vline(%s)", paste(args, collapse = ", "))
}

# Build the optional top frame, column-header, and bottom frame `table.hline()`
# expressions from `opts`. Each element is a single Typst `table.hline(...)`
# string when shown, or `NULL` when suppressed.
#
# @param opts A `"topictable_options"` object.
# @returns A named list with elements `top`, `header`, and `bottom`.
# @keywords internal
.typst_frame_hlines <- function(opts) {
  list(
    top = if (isTRUE(opts$frame$top$show)) .typst_hline(.typst_stroke(opts$frame$top, opts$rule)),
    header = if (isTRUE(opts$header$rule$show)) .typst_hline(.typst_stroke(opts$header$rule, opts$rule)),
    bottom = if (isTRUE(opts$frame$bottom$show)) .typst_hline(.typst_stroke(opts$frame$bottom, opts$rule))
  )
}

# Build the `#table(...)` `stroke:` line (without indentation) for `opts$grid`,
# or `NULL` when `grid$show` is `NULL` (inherit document).
#
# @param opts A `"topictable_options"` object.
# @returns `NULL` or a single Typst argument string ending with `","`.
# @keywords internal
.typst_grid_stroke_arg <- function(opts) {
  show <- opts$grid$show
  if (is.null(show)) {
    return(NULL)
  }
  if (isFALSE(show)) {
    return("stroke: none,")
  }
  sprintf("stroke: %s,", .typst_stroke(opts$grid, opts$rule, default_width = "0.5pt"))
}

# Build named Typst `text(...)` argument strings for a `"topictable_options_font"`
# object. When `omit_bold_false` is `TRUE`, `bold = FALSE` is omitted because
# regular weight is already active in the enclosing context.
#
# @param font_opt A `"topictable_options_font"` object.
# @param omit_bold_false Logical scalar; omit `weight: "regular"` when `TRUE`.
# @returns Character vector of Typst named argument strings.
# @keywords internal
.typst_text_args <- function(font_opt, omit_bold_false = FALSE) {
  face_arg <- if (!is.null(font_opt$face)) {
    face_val <- if (length(font_opt$face) == 1L) {
      .typst_string(font_opt$face)
    } else {
      .typst_array(.typst_string(font_opt$face))
    }
    sprintf("font: %s", face_val)
  }
  size_arg <- if (!is.null(font_opt$size)) sprintf("size: %s", font_opt$size)
  color_arg <- if (!is.null(font_opt$color)) sprintf("fill: %s", .typst_color(font_opt$color))
  bold_arg <- if (!is.null(font_opt$bold)) {
    if (isTRUE(font_opt$bold)) {
      "weight: \"bold\""
    } else if (!omit_bold_false) {
      "weight: \"regular\""
    }
  }
  italic_arg <- if (!is.null(font_opt$italic)) {
    if (isTRUE(font_opt$italic)) "style: \"italic\"" else "style: \"normal\""
  }
  c(face_arg, size_arg, color_arg, bold_arg, italic_arg)
}

# Apply a `"topictable_options_font"` style to escaped Typst markup strings.
# Empty strings are left empty so blank/missing cells remain `[]`. When
# `bold_shorthand` is `TRUE` and only `bold = TRUE` is set, emits `*text*`.
#
# @param text Character vector of escaped Typst markup.
# @param font_opt A `"topictable_options_font"` object, or `NULL`.
# @param bold_shorthand Logical scalar; use `*text*` when only `bold = TRUE`.
# @param omit_bold_false Logical scalar passed to `.typst_text_args()`.
# @returns Styled character vector of the same length as `text`.
# @keywords internal
.typst_style_markup <- function(text, font_opt, bold_shorthand = FALSE, omit_bold_false = FALSE) {
  if (length(text) == 0L || is.null(font_opt)) {
    return(text)
  }
  non_empty <- nzchar(text)
  if (!any(non_empty)) {
    return(text)
  }
  if (bold_shorthand && isTRUE(font_opt$bold) &&
      is.null(font_opt$face) && is.null(font_opt$size) &&
      is.null(font_opt$color) && is.null(font_opt$italic)) {
    text[non_empty] <- sprintf("*%s*", text[non_empty])
    return(text)
  }
  args <- .typst_text_args(font_opt, omit_bold_false = omit_bold_false)
  if (length(args) == 0L) {
    return(text)
  }
  arg_str <- paste(args, collapse = ", ")
  text[non_empty] <- sprintf("#text(%s)[%s]", arg_str, text[non_empty])
  text
}

# Convert a `"topictable_options_inset"` object to a Typst inset value: `NULL`
# when unset, a bare length when only `all` is set, or a Typst dictionary
# mapping `all` to `rest:`.
#
# @param inset_opt A `"topictable_options_inset"` object.
# @returns `NULL` or a single Typst inset expression string.
# @keywords internal
.typst_inset_value <- function(inset_opt) {
  sides <- c("x", "y", "top", "bottom", "left", "right")
  side_parts <- character(0)
  for (side in sides) {
    val <- inset_opt[[side]]
    if (!is.null(val)) {
      side_parts <- c(side_parts, sprintf("%s: %s", side, val))
    }
  }
  all_val <- inset_opt$all
  if (length(side_parts) == 0L) {
    return(all_val)
  }
  if (!is.null(all_val)) {
    side_parts <- c(side_parts, sprintf("rest: %s", all_val))
  }
  sprintf("(%s)", paste(side_parts, collapse = ", "))
}

# Build the table-scoped `#set` statements (without leading `#`) for root
# `font`, `inset`, and `gutter` options, plus a flag indicating whether table
# geometry (`inset` or `gutter`) is set in the scope.
#
# @param opts A `"topictable_options"` object.
# @returns A list with `rules` (character vector) and `scoped_table` (logical).
# @keywords internal
.typst_table_scope_rules <- function(opts) {
  text_args <- .typst_text_args(opts$font)
  inset_val <- .typst_inset_value(opts$inset)
  table_args <- c(
    if (!is.null(inset_val)) sprintf("inset: %s", inset_val),
    if (!is.null(opts$gutter$column)) sprintf("column-gutter: %s", opts$gutter$column),
    if (!is.null(opts$gutter$row)) sprintf("row-gutter: %s", opts$gutter$row)
  )
  rules <- c(
    if (length(text_args) > 0L) sprintf("set text(%s)", paste(text_args, collapse = ", ")),
    if (length(table_args) > 0L) sprintf("set table(%s)", paste(table_args, collapse = ", "))
  )
  list(rules = rules, scoped_table = length(table_args) > 0L)
}

# Wrap a standalone table's call lines in a `#[ ... ]` content scope when
# table-scoped `#set` rules are present; return `call` unchanged when empty.
#
# @param call Character vector of Typst source lines.
# @param scope_rules Character vector of `set ...` rules (without leading `#`).
# @returns Character vector of Typst source lines.
# @keywords internal
.typst_wrap_scope <- function(call, scope_rules) {
  if (length(scope_rules) == 0L) {
    return(call)
  }
  c(
    "#[",
    paste0("  #", scope_rules),
    paste0("  ", call),
    "]"
  )
}

# Map a validated vertical alignment option (`"top"`, `"middle"`, `"bottom"`,
# or `NULL`) to its Typst keyword (`"middle"` -> `"horizon"`).
#
# @param v Vertical alignment option value.
# @returns `NULL` or a single Typst alignment keyword.
# @keywords internal
.typst_valign <- function(v) {
  if (is.null(v)) {
    return(NULL)
  }
  if (identical(v, "middle")) "horizon" else v
}

# Combine optional horizontal and vertical alignment values into a Typst
# alignment expression (`"left"`, `"horizon"`, `"left + horizon"`, or `NULL`).
# Missing horizontal values (`NULL`, `NA`, or `"auto"`) yield the vertical
# keyword alone (or `NULL` when vertical is also unset) rather than invalid
# `auto + <vertical>`.
#
# @param h Horizontal alignment string (`"left"`, `"center"`, `"right"`),
#   `"auto"`, `NA_character_`, or `NULL`.
# @param v Vertical alignment string (`"top"`, `"middle"`, `"bottom"`) or `NULL`.
# @returns `NULL` or a single Typst alignment expression string.
# @keywords internal
.typst_combine_align <- function(h, v) {
  h_unset <- is.null(h) || (length(h) == 1L && is.na(h)) || identical(h, "auto")
  tv <- .typst_valign(v)
  if (h_unset && is.null(tv)) {
    return(NULL)
  }
  if (is.null(tv)) {
    return(h)
  }
  if (h_unset) {
    return(tv)
  }
  paste0(h, " + ", tv)
}

# Resolve the Typst horizontal alignment expression for topic heading lines
# (`"auto"` when `topic$heading$align$horizontal` is `NULL`).
#
# @param opts A `"topictable_options"` object.
# @returns A single Typst alignment keyword string.
# @keywords internal
.typst_heading_align <- function(opts) {
  if (is.null(opts$topic$heading$align$horizontal)) "auto" else opts$topic$heading$align$horizontal
}

# Resolve the Typst alignment expression for topic columns shown as columns,
# combining `topic$column$align$horizontal` with `topic$column$align$vertical`
# (falling back to table-wide `align$vertical`), or `"auto"` when both are
# unset.
#
# @param opts A `"topictable_options"` object.
# @returns A single Typst alignment expression string.
# @keywords internal
.typst_topic_col_align <- function(opts) {
  tc_v <- if (!is.null(opts$topic$column$align$vertical)) {
    opts$topic$column$align$vertical
  } else {
    opts$align$vertical
  }
  combined <- .typst_combine_align(opts$topic$column$align$horizontal, tc_v)
  if (is.null(combined)) "auto" else combined
}

# Resolve per-column Typst alignment strings for data columns by combining
# horizontal alignments with `header$column$align$vertical` (on `header_cols`)
# and table-wide `align$vertical`.
#
# @param h_align Character vector of resolved horizontal alignments for data
#   columns.
# @param header_cols Integer count of leading row-header data columns.
# @param opts A `"topictable_options"` object.
# @returns Character vector of Typst alignment expressions.
# @keywords internal
.typst_resolve_data_align <- function(h_align, header_cols, opts) {
  n <- length(h_align)
  if (n == 0L) {
    return(character(0))
  }
  out <- character(n)
  for (j in seq_len(n)) {
    v <- if (j <= header_cols && !is.null(opts$header$column$align$vertical)) {
      opts$header$column$align$vertical
    } else {
      opts$align$vertical
    }
    h <- if (is.na(h_align[[j]]) || identical(h_align[[j]], "auto")) NULL else h_align[[j]]
    combined <- .typst_combine_align(h, v)
    out[[j]] <- if (is.null(combined)) "auto" else combined
  }
  out
}

# Build named `table.cell(...)` attribute strings for level-1 column header
# cells (`header$fill`, `header$align`, `header$inset`).
#
# @param opts A `"topictable_options"` object.
# @returns Character vector of named `table.cell` argument strings.
# @keywords internal
.typst_header_cell_attrs <- function(opts) {
  fill_col <- opts$header$fill$color
  align_str <- .typst_combine_align(opts$header$align$horizontal, opts$header$align$vertical)
  inset_str <- .typst_inset_value(opts$header$inset)
  c(
    if (!is.null(fill_col)) sprintf("fill: %s", .typst_color(fill_col)),
    if (!is.null(align_str)) sprintf("align: %s", align_str),
    if (!is.null(inset_str)) sprintf("inset: %s", inset_str)
  )
}

# Wrap a Typst cell content expression in `table.cell(<attrs>, <content>)` when
# `attrs` is non-empty; otherwise return `content` unchanged.
#
# @param content Character vector of Typst content expressions.
# @param attrs Character vector of named `table.cell` argument strings.
# @returns Character vector of Typst cell expressions.
# @keywords internal
.typst_wrap_cell <- function(content, attrs) {
  if (length(attrs) == 0L || length(content) == 0L) {
    return(content)
  }
  sprintf("table.cell(%s, %s)", paste(attrs, collapse = ", "), content)
}

# Build the Typst wrapper expressions (`open`, `close`, `mark_expr`) for
# styling topic heading lines and their repeated continuation mark according to
# `topic$heading$font`.
#
# @param heading_font A `"topictable_options_font"` object (`opts$topic$heading$font`).
# @returns A list with `open`, `close`, and `mark_expr` strings.
# @keywords internal
.typst_heading_style_wrap <- function(heading_font) {
  if (isTRUE(heading_font$bold) &&
      is.null(heading_font$face) && is.null(heading_font$size) &&
      is.null(heading_font$color) && is.null(heading_font$italic)) {
    return(list(open = "strong(", close = ")", mark_expr = "strong(topictable-topic-continued)"))
  }
  args <- .typst_text_args(heading_font)
  if (length(args) == 0L) {
    return(list(open = "", close = "", mark_expr = "topictable-topic-continued"))
  }
  arg_str <- paste(args, collapse = ", ")
  list(
    open = sprintf("text(%s, ", arg_str),
    close = ")",
    mark_expr = sprintf("text(%s, topictable-topic-continued)", arg_str)
  )
}

# Build the `#table(...)` `fill:` argument line (without indentation) for
# table-wide `fill$color` and (on plain tables) `fill$stripe`, or `NULL` when
# unset.
#
# @param fill_opt A `"topictable_options_fill"` object (`opts$fill`).
# @param plain Logical scalar: `TRUE` for plain tables (emits `(x, y) => ...`
#   for `stripe`), `FALSE` for topic tables (where striping is applied per body
#   row in `.typst_topic_builder()`).
# @returns `NULL` or a single Typst argument string ending with `","`.
# @keywords internal
.typst_table_fill_arg <- function(fill_opt, plain = TRUE) {
  has_color <- !is.null(fill_opt$color)
  has_stripe <- plain && !is.null(fill_opt$stripe)
  if (!has_color && !has_stripe) {
    return(NULL)
  }
  if (!has_stripe) {
    return(sprintf("fill: %s,", .typst_color(fill_opt$color)))
  }
  base <- if (has_color) .typst_color(fill_opt$color) else "none"
  sprintf(
    "fill: (x, y) => if y > 0 and calc.rem(y, 2) == 0 { %s } else { %s },",
    .typst_color(fill_opt$stripe),
    base
  )
}

# Format a topic-column `table.cell(...)` expression in `.typst_topic_builder()`,
# adding `fill:` when `topic$column$fill$color` is set.
#
# @param span_expr Typst expression for `rowspan`.
# @param breakable Logical scalar for `breakable:`.
# @param body_expr Typst expression for the cell body.
# @param stroke Optional Typst stroke expression string (e.g. `"(bottom: none)"`).
# @param fill Optional Typst `rgb(...)` expression string.
# @returns A single Typst `table.cell(...)` expression string.
# @keywords internal
.typst_topic_span_cell <- function(span_expr, breakable, body_expr, stroke = NULL, fill = NULL) {
  args <- c(
    sprintf("rowspan: %s", span_expr),
    sprintf("breakable: %s", if (breakable) "true" else "false"),
    if (!is.null(stroke)) sprintf("stroke: %s", stroke),
    if (!is.null(fill)) sprintf("fill: %s", fill),
    body_expr
  )
  sprintf("table.cell(%s)", paste(args, collapse = ", "))
}

# Format a single-row topic-column cell expression in `.typst_topic_builder()`,
# wrapping `body_expr` in `table.cell(fill: ..., ...)` only when `fill` is set.
#
# @param body_expr Typst expression for the cell body.
# @param fill Optional Typst `rgb(...)` expression string.
# @returns A single Typst cell expression string.
# @keywords internal
.typst_topic_single_cell <- function(body_expr, fill = NULL) {
  if (is.null(fill)) body_expr else sprintf("table.cell(fill: %s, %s)", fill, body_expr)
}

# The Typst functions that give the width a table has when nothing narrows
# it, written before each table that asks for room for its marks (see
# `.typst_topic_call()`).
#
# That width is the widest cell of each column, with the heading lines
# across all of them, so it is measured on a table of the column header and
# of one row for all the others: under the column header as the table has
# it, one spanning cell that is a stack of the heading lines (in a table
# that has any), and one row whose cell in each column is a stack of the
# column's cells (`topictable-topic-width`). Typst sizes that table's columns
# as it sizes the whole table's (the same insets, fixed widths and spanning
# cells), and lays each cell out once, not once to size its column and once
# more for its row, with no row to build for each of them.
#
# A document can give the cells of a row a text of their own (`#show
# table.cell.where(y: 0): strong` for the column header), and a cell is as
# wide as its text in its row. The column header is in the row it has in
# the table, so a rule for it is a rule for it here, and for nothing else.
# The heading lines are all in the row of the first one, and the cells of
# the other rows all in the first of those rows: what a document sets for a
# row further down by the row's number is not what they are measured with.
#
# The cells are read from the table itself (`topictable-topic-cells`, from
# `whole.children`): the column header as it is (the `table.header` of the
# first level), the heading lines from theirs, a rule skipped, and each body
# cell in the column it falls in (tracking columns occupied by `rowspan`
# cells from rows above). Typst holds a plain cell as a `table.cell` with
# nothing but its body, and a spanning topic cell adds only `rowspan` and
# `breakable` (plus `fill` when cell fill styling is active). A cell with
# anything else set that is not a heading line as this package writes one
# (across all the columns, with its alignment and optional fill) can only
# come from a raw column and can be anything: a table with one has no cells
# to give (`none`), and is measured whole.
#
# @param cell_fields Character vector of allowed `table.cell` field names on
#   body cells.
# @param line_fields Character vector of allowed `table.cell` field names on
#   level-2 heading-line cells.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_width_defs <- function(cell_fields = c("body", "rowspan", "breakable"),
                                    line_fields = c("body", "colspan", "align")) {
  cell_allow <- paste(.typst_string(cell_fields), collapse = ", ")
  line_allow <- paste(.typst_string(line_fields), collapse = ", ")
  c(
    "#let topictable-topic-cells(whole) = {",
    "  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }",
    "  let head = ()",
    "  let columns = range(count).map(column => ())",
    "  let lines = ()",
    "  let busy = (0,) * count",
    "  let column = 0",
    "  for child in whole.children {",
    "    let header = child.func() == table.header",
    "    if header and child.at(\"level\", default: 1) == 1 {",
    "      head.push(child)",
    "      continue",
    "    }",
    "    for cell in if header { child.children } else { (child,) } {",
    "      if cell.func() in (table.hline, table.vline) { continue }",
    "      let fields = if cell.func() == table.cell { cell.fields().keys() } else { (\"body\",) }",
    sprintf("      if not header and fields.all(field => field in (%s)) {", cell_allow),
    "        while busy.at(column) > 0 {",
    "          busy.at(column) -= 1",
    "          column = calc.rem(column + 1, count)",
    "        }",
    "        columns.at(column).push(if cell.func() == table.cell { cell.body } else { cell })",
    "        busy.at(column) = cell.at(\"rowspan\", default: 1) - 1",
    "        column = calc.rem(column + 1, count)",
    "      } else if (header and cell.at(\"colspan\", default: 1) == count",
    sprintf("        and fields.all(field => field in (%s))) {", line_allow),
    "        lines.push(cell.body)",
    "      } else {",
    "        return none",
    "      }",
    "    }",
    "  }",
    "  (head: head, columns: columns, lines: lines)",
    "}",
    "#let topictable-topic-width(whole) = {",
    "  let cells = topictable-topic-cells(whole)",
    "  if cells == none { return measure(whole).width }",
    "  measure(table(",
    "    columns: whole.columns,",
    "    ..cells.head,",
    "    ..if cells.lines.len() > 0 { (table.cell(colspan: cells.columns.len(), stack(..cells.lines)),) },",
    "    ..cells.columns.map(column => stack(..column)),",
    "  )).width",
    "}"
  )
}

# The Typst functions behind the mark of a repeated heading line, written
# before each table that has a heading line and a mark.
#
# Typst repeats a `table.header` row as it is, so the row has to find out
# for itself whether it is a repeat. Each heading line has the number of its
# group, and a state holds, for each table being laid out, the number of its
# line laid out last: a line that finds its own number there for its own
# table is a repeat (`topictable-topic-line`). A table is named by the
# location of the `context` it is called in (`id`, as its rows' markers
# are; see `.typst_topic_column_defs()`), so the lines of another table laid
# out in between (a table in the page header or footer, between the pages
# of a long table) neither take a table's place in the state nor are taken
# for its repeats. A table's first line finds no entry of its own, and the
# table removes its entry after its last row (`.typst_topic_line_done()`),
# so the state holds only the tables being laid out where it is read: one
# entry for a table in the page header, however many pages it is on.
#
# As in a topic column, what a line shows cannot change the layout it was
# decided from: a line has its text in the flow, with nothing else that
# takes height (`topictable-topic-line-claim` only asks for width). On a
# repeat, the flow holds a hidden copy of the line and the visible repeat is
# placed out of the flow over it as one paragraph (`body` followed by the
# mark where that adds no line), so that justified or wrapped text never
# breaks differently from an underlying visible copy and paints the mark
# over its own text (Typst 0.15.1). The repeat is a PDF
# artifact, as the repeated header row it stands in is.
#
# @param mark_expr Typst expression for the styled heading-line continuation
#   mark (default `"strong(topictable-topic-continued)"`).
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_line_defs <- function(mark_expr = "strong(topictable-topic-continued)") {
  c(
    "#let topictable-topic-line-shown = state(\"topictable-topic-line-shown\", ())",
    "#let topictable-topic-line-claim(group, body) = stack(body, context block(",
    sprintf("  width: measure(body + %s).width,", mark_expr),
    "  height: 0pt,",
    "))",
    "#let topictable-topic-line(id, group, body, claim: false) = {",
    "  let flow = if claim { topictable-topic-line-claim(group, body) } else { body }",
    "  context if (id, group) in topictable-topic-line-shown.get() {",
    "    place(top + left, pdf.artifact(layout(size => {",
    "      body",
    sprintf("      if topictable-topic-room(size.width, body, %s) {", mark_expr),
    sprintf("        %s", mark_expr),
    "      }",
    "    })))",
    "    hide(flow)",
    "  } else {",
    "    flow",
    "  }",
    "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id) + ((id, group),))",
    "}"
  )
}

# The Typst source, in a table's call, that removes the table's entry from
# the state of its heading lines after its last row (see
# `.typst_topic_line_defs()`).
#
# @returns One line of Typst source.
# @keywords internal
.typst_topic_line_done <- function() {
  "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))"
}

# The Typst functions behind a topic column shown as a column, written
# before each table that can have one.
#
# Which rows start a page (or a page column) is worked out once for the
# whole table, and the builder uses those page starts to split spanning
# topic cells: each row has one marker (`topictable-topic-row`, metadata
# that shows nothing), placed with no size at `top + left` of the row's
# first data cell (or of the innermost topic column when there are no data
# columns) by `topictable-topic-mark`, so its horizontal position does not
# depend on cell alignment or text width. The `context` the table is written
# in (see `.typst_topic_call()`) asks where the table's markers were laid
# out. A row starts a page (or page column) when `topictable-topic-starts`
# finds its marker on another page than the marker of the row above, or
# higher up or in another horizontal position on the same page, including
# rows as tall as a page column (Typst 0.15.1).
#
# A marker says which table it is of and which of the table's rows. The
# table is named by where it is written: the location of the `context` it
# is called in, which `topictable-topic-mark` is given and which every
# printed copy of a table has for itself. In the order of a document the
# markers of two tables can lie among each other (a table in the page header
# is written again between the rows of a table that runs over pages), and
# anything can carry the label, so a table takes a marker for its own by
# that name alone, and a row's marker by the row's number. The two kinds of
# topic cell, each emitted only where its span starts (covered rows inside a
# span push nothing for that column):
#
# * `topictable-topic-first`, a group's first row: the value, spanning down
#   to the earlier of the group's last row and the row before the next page
#   start.
# * `topictable-topic-more`, a row that starts a page (or page column)
#   inside a continuing group: `hide(body)` in the flow (so the mark never
#   adds width or height), and over it the value visible as a PDF artifact,
#   with the mark where the mark adds no line (`topictable-topic-room`),
#   spanning down to the earlier of the group's last row and the row before
#   the next page start.
#
# A cell has no `context` of its own for this: cells that each read a state
# written by the cell above cost a layout pass of the whole table for every
# step from where a row is to what its cell shows, with every cell worked
# out again in each pass, which is several times the layout of a plain
# table.
#
# Every topic cell is one unbreakable block (`block(breakable: false, ...)`),
# so a topic value is kept in one piece on one page. Because a cell spans
# its group's rows, a wrapped value flows over the height of all rows in its
# span rather than stretching a single row.
#
# Two things Typst cannot lay out right are refused with a compile error
# that says what to do, instead of running off the page or over the next
# column. Both are about the values; the mark is never the cause:
#
# * a topic value that runs past the page's bottom margin: Typst moves an
#   unbreakable block that does not fit what is left of a page to the top
#   of the next, and lets one that does not fit there either run off it
#   (`topictable-topic-fits`, in every `first` and `more` cell, compares
#   where the cell is on its page and the height of its value, at the width
#   its column got, with the page's height less its bottom margin and less
#   the cell's bottom inset, which the row needs under the value; a page of
#   automatic height has no bottom to run past);
# * a topic column narrower than the longest word of its values, as Typst
#   lets a word that does not fit its column run over the next one
#   (checked once in column order before any cell is laid out; see
#   `.typst_topic_narrow_defs()`).
#
# A message names the table by its caption when it has one, and says that
# the other columns take the table's whole width instead of printing a
# width below zero.
#
# The repeated value is a PDF artifact, like a repeated table header: a
# screen reader reads each value once, in its group's first row.
#
# A `level` is the number of a topic column among all the table's topic
# columns, outer to inner, whichever of them are shown as columns.
#
# @param words The words the values of each topic column need room for, one
#   string of Typst source per topic column (see `.typst_topic_words()`).
# @param repeats The values of each topic column that a table with room
#   gives the width of, with the mark: those of the cells that can show a
#   repeat, one Typst array of content per topic column (see
#   `.typst_content_array()`), an empty one for a column that asks for
#   nothing.
# @param caption The table's caption, for the error messages, or `NULL`.
# @param continued_expr Typst expression for the topic-column continuation mark
#   (default `"topictable-topic-continued"`).
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_column_defs <- function(words, repeats, caption = NULL,
                                     continued_expr = "topictable-topic-continued") {
  where <- if (is.null(caption)) "" else paste0("in the table \"", caption, "\", ")
  c(
    sprintf("#let topictable-topic-where = %s", .typst_string(where)),
    "#let topictable-topic-words = (",
    paste0("  ", words, ","),
    ")",
    "#let topictable-topic-repeats = (",
    paste0("  ", repeats, ","),
    ")",
    "#let topictable-topic-row(id, row) = [#metadata((table: id, row: row))<topictable-topic-row>]",
    "#let topictable-topic-mark(id, row, cell) = {",
    "  let marker = place(top + left, topictable-topic-row(id, row))",
    "  if cell.func() == table.cell {",
    "    let fields = cell.fields()",
    "    let body = fields.remove(\"body\")",
    "    table.cell(marker + body, ..fields)",
    "  } else {",
    "    marker + cell",
    "  }",
    "}",
    "#let topictable-topic-starts(id, rows) = {",
    "  let places = (none,) * rows",
    "  for marker in query(selector(<topictable-topic-row>).after(here())) {",
    "    let value = marker.value",
    "    if type(value) != dictionary or value.at(\"table\", default: none) != id { continue }",
    "    if places.at(value.row - 1) == none { places.at(value.row - 1) = marker.location().position() }",
    "  }",
    "  range(rows).map(row => {",
    "    let place = places.at(row)",
    "    let above = if row > 0 { places.at(row - 1) }",
    "    place != none and (above == none or place.page != above.page or place.y < above.y or place.x != above.x)",
    "  })",
    "}",
    "#let topictable-topic-margin(side, width, height) = {",
    "  let margin = page.margin",
    "  if type(margin) == dictionary {",
    "    let axis = if side in (\"left\", \"right\") { \"x\" } else { \"y\" }",
    "    let other = if side == \"left\" { \"inside\" } else if side == \"right\" { \"outside\" } else { none }",
    "    let fallback = margin.at(axis, default: margin.at(\"rest\", default: auto))",
    "    margin = margin.at(side, default: if other == none { fallback } else { margin.at(other, default: fallback) })",
    "  }",
    "  if margin == auto {",
    "    let known = (width, height).filter(d => d != auto)",
    "    margin = if known.len() == 0 { 0pt } else { 2.5 / 21 * calc.min(..known) }",
    "  }",
    "  let margin = 0% + margin",
    "  let of = if side in (\"left\", \"right\") { width } else { height }",
    "  margin.ratio * (if of == auto { 0pt } else { of }) + margin.length.to-absolute()",
    "}",
    "#let topictable-topic-fits(level, body) = place(top + left, layout(size => context {",
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height != auto {",
    "    let inset = table.inset",
    "    if type(inset) == dictionary { inset = inset.at(\"bottom\", default: inset.at(\"y\", default: inset.at(\"rest\", default: 0pt))) }",
    "    if type(inset) not in (length, relative, ratio) { inset = 0pt }",
    "    let room = (height - topictable-topic-margin(\"bottom\", width, height) - (0% + inset).length.to-absolute()",
    "      - here().position().y)",
    "    let needed = measure(width: size.width, body).height",
    "    assert(needed <= room + 0.01pt, message: \"topictable: \" + topictable-topic-where + \"a value of the topic column \"",
    "      + repr(topictable-topic-names.at(level - 1)) + \" is too tall for the page. A topic value is kept in one piece:\"",
    "      + \" this one needs \" + repr(needed) + \" and the page has \" + repr(room) + \" for it. Shorten it, give the table\"",
    "      + \" more width, or put topic columns in the heading line (the topic_layout argument).\")",
    "  }",
    "}))",
    "#let topictable-topic-claim(level, body) = stack(body, context block(",
    sprintf("  width: measure(stack(..topictable-topic-repeats.at(level - 1).map(value => value + %s))).width,", continued_expr),
    "  height: 0pt,",
    "))",
    "#let topictable-topic-head(level, body, claim: false) = if claim { topictable-topic-claim(level, body) } else { body }",
    "#let topictable-topic-first(row, level, body) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  topictable-topic-fits(level, body)",
    "  body",
    "})",
    "#let topictable-topic-more(row, level, body, flow: true) = block(breakable: false, {",
    "  set text(hyphenate: false)",
    "  place(top + left, pdf.artifact(layout(size => {",
    "    body",
    sprintf("    if topictable-topic-room(size.width, body, %s) { %s }", continued_expr, continued_expr),
    "  })))",
    "  topictable-topic-fits(level, body)",
    "  if flow { hide(body) }",
    "})"
  )
}

# The distinct values of a topic column and, for each row, which of them the
# row has. A missing value and an empty one are two values: they are two
# groups, and a heading line names them differently.
#
# @param text The column's escaped cell texts, one per row.
# @param missing Whether each row's value is missing.
# @returns A list of `index` (for each row, the place of its value among the
#   distinct ones, counted from 0 as Typst counts), and the distinct values'
#   `text` and `missing`.
# @keywords internal
.typst_topic_distinct <- function(text, missing) {
  key <- paste(missing, text)
  first <- !duplicated(key)
  list(index = match(key, key[first]) - 1L, text = text[first], missing = missing[first])
}

# The data of a table with topic columns, written once for every form the
# table can take (see `.typst_topic_builder()`): the topic columns' header
# cells, their distinct values as a cell shows them and as a heading line
# does, and the rows.
#
# A row is `(start, topics, data)`: the level of the outermost topic column
# whose group the row starts (one more than the number of topic columns for
# a row that starts none: a row that starts a group starts one in every
# column inside it), for each topic column the place of the row's value
# among the column's distinct values, and the row's data cells.
#
# @param heads The header cells of the topic columns, as Typst content.
# @param values,pieces For each topic column, its distinct values as a
#   Typst array of content (see `.typst_array()`): as a cell shows them, and
#   as a heading line does.
# @param start,index,cells For each row: `start`; a matrix of the places of
#   its topic values, one column per topic column; and its data cells, as
#   one Typst array per row.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_data <- function(heads, values, pieces, start, index, cells) {
  c(
    sprintf("#let topictable-topic-heads = %s", .typst_array(heads)),
    "#let topictable-topic-values = (",
    paste0("  ", values, ","),
    ")",
    "#let topictable-topic-pieces = (",
    paste0("  ", pieces, ","),
    ")",
    "#let topictable-topic-rows = (",
    sprintf(
      "  (%d, %s, %s),", start,
      apply(index, 1, .typst_array),
      cells
    ),
    ")"
  )
}

# The Typst function that builds a table with topic columns in one of its
# forms, from the table's data (see `.typst_topic_data()`).
#
# The form is the number of outermost topic columns that are in the heading
# line; the others are columns, at the left. So the rows are written once,
# and "column" (form 0), "header" (every topic column) and a mixed layout
# are one table built three ways. A heading line stands above each row that
# starts a group of a topic column in it, with the values of those columns
# joined by ", ".
#
# `topictable-topic-group-ends` finds, for every row and topic level, the
# exclusive end of the group (`group-ends`), and a backward pass over
# `starts` finds the next row that starts a page (`next-start`). For each
# topic column shown as a column, a cell is emitted only on rows that start
# a group of that level (`first`), start a page inside a continuing group
# (`more`), or continue an empty middle or unbreakable tail piece; covered
# rows emit nothing for that column. When `plan` is given (see
# `.typst_topic_keep_defs()`), groups that fit on one page are marked
# `breakable: false` so Typst keeps them whole; groups longer than a page
# are `breakable: true` (with unbreakable opening head-spans and closing
# tail-spans where a wrapped value is taller than a short piece) and split
# at page starts, with `flow: false` on `more` whenever the repeated
# piece's rows already hold the value's height. When `topic_rules` is
# `TRUE`, each horizontal rule specifies its explicit grid row
# `y: number + group` so active outer rowspans cannot shift the rule down a
# row. The row marker is placed via `mark` on each row's first data cell
# when any topic column is shown as a column; when a table has no data
# columns, the innermost topic column keeps one cell per row so every row
# still carries a marker, while outer topic columns span as usual.
#
# What the cells, the header cells, the heading lines, the page starts, the
# row marker and the keep-together plan are is given by the caller (see
# `.typst_topic_call()`): the real functions with `starts`, `mark` and
# `plan`, or plain ones with the defaults `starts: ()`,
# `mark: topictable-topic-plain`, and `plan: none` where the table is only
# measured (so spans run to group ends with no markers and no keep-together
# measurement).
#
# @param n_topic The number of topic columns.
# @param tracks The Typst track sizes of the data columns, as one Typst
#   array.
# @param align The alignment of each data column.
# @param header_cols The number of leading data columns that label their
#   rows.
# @param heads The header cells of the data columns, as Typst content.
# @param topic_rules Whether to draw a horizontal rule above each row after
#   the first that starts a topic group.
# @param opts A `"topictable_options"` object controlling styling options.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_builder <- function(n_topic, tracks, align, header_cols, heads,
                                 topic_rules = FALSE, opts = topictable_options()) {
  n_data <- length(heads)
  span_end_level <- if (n_data > 0) n_topic else n_topic - 1L
  show_topic_rules <- isTRUE(topic_rules) || isTRUE(opts$topic$rule$show)
  topic_rule_stroke <- if (show_topic_rules) .typst_stroke(opts$topic$rule, opts$rule, default_width = "0.5pt") else NULL
  heading_repeat <- if (isTRUE(opts$topic$heading$repeating)) "" else "repeat: false, "
  heading_align <- .typst_heading_align(opts)
  heading_fill <- if (is.null(opts$topic$heading$fill$color)) "" else sprintf("fill: %s, ", .typst_color(opts$topic$heading$fill$color))
  heading_sep <- .typst_escape_inline(opts$topic$heading$sep)
  heading_style <- .typst_heading_style_wrap(opts$topic$heading$font)
  tc_fill <- if (is.null(opts$topic$column$fill$color)) NULL else .typst_color(opts$topic$column$fill$color)
  topic_col_align <- .typst_topic_col_align(opts)
  grid_arg <- .typst_grid_stroke_arg(opts)
  fill_arg <- .typst_table_fill_arg(opts$fill, plain = FALSE)
  stripe_rgb <- if (is.null(opts$fill$stripe)) NULL else .typst_color(opts$fill$stripe)
  vline_line <- if (header_cols > 0 && isTRUE(opts$header$column$rule$show)) {
    sprintf(
      "    %s,",
      .typst_vline(sprintf("%d - form", n_topic + header_cols), .typst_stroke(opts$header$column$rule, opts$rule))
    )
  }
  header_repeat <- if (isTRUE(opts$header$repeating)) "true" else "false"
  hlines <- .typst_frame_hlines(opts)
  top_hline <- if (!is.null(hlines$top)) sprintf("      %s,", hlines$top)
  header_hline <- if (!is.null(hlines$header)) sprintf("      %s,", hlines$header)
  bottom_hline <- if (!is.null(hlines$bottom)) sprintf("    %s,", hlines$bottom)
  header_attrs <- .typst_header_cell_attrs(opts)
  topic_head_expr <- if (length(header_attrs) == 0L) {
    "head(level + 1, topictable-topic-heads.at(level))"
  } else {
    sprintf(
      "table.cell(%s, head(level + 1, topictable-topic-heads.at(level)))",
      paste(header_attrs, collapse = ", ")
    )
  }
  data_cell_lines <- if (n_data > 0) {
    if (is.null(stripe_rgb)) {
      c(
        "    for (j, cell) in data.enumerate() {",
        sprintf("      cells.push(if j == 0 and form < %d { mark(number, cell) } else { cell })", n_topic),
        "    }"
      )
    } else {
      c(
        "    let stripe = calc.rem(number, 2) == 0",
        "    for (j, cell) in data.enumerate() {",
        "      let c = if stripe {",
        "        if cell.func() == table.cell {",
        "          if \"fill\" in cell.fields() { cell } else {",
        "            let fields = cell.fields()",
        "            let body = fields.remove(\"body\")",
        sprintf("            table.cell(fill: %s, body, ..fields)", stripe_rgb),
        "          }",
        "        } else {",
        sprintf("          table.cell(fill: %s, cell)", stripe_rgb),
        "        }",
        "      } else {",
        "        cell",
        "      }",
        sprintf("      cells.push(if j == 0 and form < %d { mark(number, c) } else { c })", n_topic),
        "    }"
      )
    }
  } else {
    c(
      sprintf("    let inner = topictable-topic-values.at(%d).at(topics.at(%d))", n_topic - 1L, n_topic - 1L),
      sprintf(
        "    let body = if start <= %d { first(number, %d, inner) } else if page-start { more(number, %d, inner) } else { [] }",
        n_topic, n_topic, n_topic
      ),
      sprintf("    cells.push(mark(number, %s))", .typst_topic_single_cell("body", tc_fill))
    )
  }
  c(
    "#let topictable-topic-table(form, first, more, head, line, starts: (), mark: topictable-topic-plain, plan: none) = {",
    "  let n = topictable-topic-rows.len()",
    sprintf("  let group-ends = topictable-topic-group-ends(topictable-topic-rows, %d)", n_topic),
    "  let next-start = (n,) * n",
    "  let next-p = n",
    "  for i in range(n).rev() {",
    "    next-start.at(i) = next-p",
    "    if starts.at(i, default: false) { next-p = i }",
    "  }",
    sprintf("  let mid-at = (-1,) * %d", n_topic),
    sprintf("  let tail-at = (-1,) * %d", n_topic),
    "  let cells = ()",
    "  let group = 0",
    "  for (number, row) in topictable-topic-rows.enumerate(start: 1) {",
    "    let (start, topics, data) = row",
    if (show_topic_rules) {
      c(
        sprintf("    if number > 1 and start <= %d {", n_topic),
        sprintf(
          "      cells.push(if start <= form { %s } else { %s })",
          .typst_hline(topic_rule_stroke, "y: number + group"),
          .typst_hline(topic_rule_stroke, c("y: number + group", "start: start - 1 - form"))
        ),
        "    }"
      )
    },
    "    if start <= form {",
    "      group += 1",
    sprintf(
      "      cells.push(table.header(level: 2, %stable.cell(colspan: %d - form, align: %s, %sline(group, %s",
      heading_repeat, n_topic + n_data, heading_align, heading_fill, heading_style$open
    ),
    sprintf(
      "        range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([%s]),",
      heading_sep
    ),
    sprintf("      %s))))", heading_style$close),
    "    }",
    "    let i = number - 1",
    "    let page-start = starts.at(i, default: false)",
    sprintf("    for level in range(form, %d) {", span_end_level),
    "      let g-end = group-ends.at(i).at(level)",
    "      let ns = next-start.at(i)",
    "      if start <= level + 1 {",
    "        mid-at.at(level) = -1",
    "        let value = topictable-topic-values.at(level).at(topics.at(level))",
    "        let body = first(number, level + 1, value)",
    "        let keep-group = plan != none and plan.fits.at(level).at(i)",
    "        let h-end = if plan != none { plan.head-ends.at(level).at(i) }",
    "        let t-start = if plan != none { plan.tail-starts.at(level).at(i) }",
    "        tail-at.at(level) = if not keep-group and t-start != none { t-start } else { -1 }",
    "        if keep-group {",
    "          let span = calc.min(g-end, ns) - i",
    sprintf(
      "          cells.push(if span > 1 { %s } else { %s })",
      .typst_topic_span_cell("span", FALSE, "body", fill = tc_fill),
      .typst_topic_single_cell("body", tc_fill)
    ),
    "        } else if h-end != none {",
    "          let span-end = calc.min(h-end, ns)",
    "          let span = span-end - i",
    "          let cont = span-end == h-end and not starts.at(h-end, default: false)",
    "          if cont and h-end != tail-at.at(level) { mid-at.at(level) = h-end }",
    "          cells.push(if cont {",
    sprintf("            %s", .typst_topic_span_cell("span", FALSE, "body", stroke = "(bottom: none)", fill = tc_fill)),
    "          } else if span > 1 {",
    sprintf("            %s", .typst_topic_span_cell("span", FALSE, "body", fill = tc_fill)),
    "          } else {",
    sprintf("            %s", .typst_topic_single_cell("body", tc_fill)),
    "          })",
    "        } else if t-start != none {",
    "          let span-end = calc.min(t-start, ns)",
    "          let span = span-end - i",
    "          let cont = span-end == t-start and not starts.at(t-start, default: false)",
    "          cells.push(if cont {",
    sprintf("            %s", .typst_topic_span_cell("span", TRUE, "body", stroke = "(bottom: none)", fill = tc_fill)),
    "          } else if span > 1 {",
    sprintf("            %s", .typst_topic_span_cell("span", TRUE, "body", fill = tc_fill)),
    "          } else {",
    sprintf("            %s", .typst_topic_single_cell("body", tc_fill)),
    "          })",
    "        } else {",
    "          let span = calc.min(g-end, ns) - i",
    sprintf(
      "          cells.push(if span > 1 { %s } else { %s })",
      .typst_topic_span_cell("span", TRUE, "body", fill = tc_fill),
      .typst_topic_single_cell("body", tc_fill)
    ),
    "        }",
    "      } else if page-start {",
    "        mid-at.at(level) = -1",
    "        let value = topictable-topic-values.at(level).at(topics.at(level))",
    "        let ts = tail-at.at(level)",
    "        let piece-end = calc.min(g-end, ns)",
    "        let piece-span = piece-end - i",
    "        let in-flow = plan == none or plan.cum-h.at(piece-end) - plan.cum-h.at(i) + (piece-span - 1) * plan.gutter < plan.val-h.at(level).at(topics.at(level)) + 0.01pt",
    "        let body = if in-flow { more(number, level + 1, value) } else { more(number, level + 1, value, flow: false) }",
    "        if ts == i {",
    "          tail-at.at(level) = -1",
    sprintf(
      "          cells.push(if piece-span > 1 { %s } else { %s })",
      .typst_topic_span_cell("piece-span", FALSE, "body", fill = tc_fill),
      .typst_topic_single_cell("body", tc_fill)
    ),
    "        } else if ts > i and ts < piece-end {",
    sprintf("          cells.push(%s)", .typst_topic_span_cell("ts - i", TRUE, "body", stroke = "(bottom: none)", fill = tc_fill)),
    "        } else {",
    sprintf(
      "          cells.push(if piece-span > 1 { %s } else { %s })",
      .typst_topic_span_cell("piece-span", TRUE, "body", fill = tc_fill),
      .typst_topic_single_cell("body", tc_fill)
    ),
    "        }",
    "      } else if i == tail-at.at(level) {",
    "        mid-at.at(level) = -1",
    "        tail-at.at(level) = -1",
    "        let span = calc.min(g-end, ns) - i",
    sprintf("        cells.push(%s)", .typst_topic_span_cell("span", FALSE, "[]", stroke = "(top: none)", fill = tc_fill)),
    "      } else if i == mid-at.at(level) {",
    "        mid-at.at(level) = -1",
    "        let ts = tail-at.at(level)",
    "        let lim = if ts > i { calc.min(ts, ns) } else { calc.min(g-end, ns) }",
    "        let span = lim - i",
    "        let cont = ts > i and lim == ts and not starts.at(ts, default: false)",
    "        cells.push(if cont {",
    sprintf("          %s", .typst_topic_span_cell("span", TRUE, "[]", stroke = "(top: none, bottom: none)", fill = tc_fill)),
    "        } else {",
    sprintf("          %s", .typst_topic_span_cell("span", TRUE, "[]", stroke = "(top: none)", fill = tc_fill)),
    "        })",
    "      }",
    "    }",
    data_cell_lines,
    "  }",
    "  table(",
    sprintf("    columns: (auto,) * (%d - form) + %s,", n_topic, tracks),
    sprintf("    align: (%s,) * (%d - form) + %s,", topic_col_align, n_topic, .typst_array(align)),
    if (!is.null(grid_arg)) paste0("    ", grid_arg),
    if (!is.null(fill_arg)) paste0("    ", fill_arg),
    vline_line,
    "    table.header(",
    sprintf("      repeat: %s,", header_repeat),
    top_hline,
    sprintf("      ..range(form, %d).map(level => %s),", n_topic, topic_head_expr),
    if (n_data > 0) paste0("      ", paste0(heads, ",", collapse = " ")),
    header_hline,
    "    ),",
    "    ..cells,",
    bottom_hline,
    "  )",
    "}"
  )
}

# The Typst function that resolves each column's track width in `avail`
# (probed via a zero-inset layout row) and checks, in column order (`form`
# to `n_topic - 1`), that every topic column shown as a column is at least
# as wide as the longest word of its values (`topictable-topic-narrow`).
# Running this once before any cell is laid out makes the refusal order
# deterministic from outermost to innermost column rather than depending on
# the order Typst lays out rowspan cells. Each column is checked in the
# first body row (`y = 1`, or `y = 2` under a heading line) with
# `hyphenate: false`, so document rules for body cells and custom
# `table.inset` apply as they do to the table's values and header-row rules
# do not. Returns `(whole: whole, cells: cells, col-widths: col-widths)` so
# `topictable-topic-plan` can reuse the probed widths, or `none` when no
# topic column is shown as a column (`form >= n_topic`).
#
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_narrow_defs <- function() {
  c(
    "#let topictable-topic-narrow(form, avail, head, line) = {",
    "  let n-topic = topictable-topic-names.len()",
    "  if form >= n-topic { return none }",
    "  let whole = topictable-topic-table(",
    "    form, topictable-topic-plain, topictable-topic-plain, head, line,",
    "  )",
    "  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }",
    "  let cells = topictable-topic-cells(whole)",
    "  let probe(col) = {",
    "    let row = range(count).map(c => table.cell(inset: 0pt, if c == col { layout(s => block(width: 0pt, height: s.width)) } else { [] }))",
    "    if cells != none {",
    "      table(",
    "        columns: whole.columns,",
    "        ..cells.head,",
    "        ..if cells.lines.len() > 0 { (table.cell(colspan: count, block(height: 0pt, stack(..cells.lines))),) },",
    "        ..cells.columns.map(c => block(height: 0pt, stack(..c))),",
    "        ..row,",
    "      )",
    "    } else {",
    "      table(columns: whole.columns, ..whole.children, ..row)",
    "    }",
    "  }",
    "  let base = measure(width: avail, probe(-1)).height",
    "  let col-widths = range(count).map(c => calc.max(0pt, measure(width: avail, probe(c)).height - base))",
    "  let zero-row = range(count).map(_ => table.cell(inset: 0pt)[])",
    "  for level in range(form, n-topic) {",
    "    let col = level - form",
    "    let _ = measure(width: avail, table(",
    "      columns: col-widths,",
    "      table.header(..zero-row),",
    "      ..if form > 0 { (table.cell(colspan: count, inset: 0pt)[],) },",
    "      ..range(count).map(c => if c == col {",
    "        set text(hyphenate: false)",
    "        layout(size => {",
    "          let needed = topictable-topic-word-width(topictable-topic-words.at(level), cell: true)",
    "          assert(needed <= size.width + 0.01pt, message: \"topictable: \" + topictable-topic-where + \"the topic column \"",
    "            + repr(topictable-topic-names.at(level)) + \" is narrower than the longest word of its values, which needs \"",
    "            + repr(needed) + \" \" + if size.width > 0pt { \"of \" + repr(size.width) } else {",
    "              \"where the other columns already take the table's whole width\"",
    "            } + \". Shorten it, give the table more width, or put topic columns in the heading line (the\"",
    "            + \" topic_layout argument).\")",
    "        })",
    "      } else {",
    "        table.cell(inset: 0pt)[]",
    "      }),",
    "    ))",
    "  }",
    "  (whole: whole, cells: cells, col-widths: col-widths)",
    "}"
  )
}

# The Typst function that decides, for every topic group at every spanning
# level, whether the group fits on one page (the page body height less the
# repeated column header, less the group's repeating heading line if any,
# and for the table's first group less the height of an enclosing figure's
# top caption). All cell heights are measured with `measure()` at the
# table's resolved column track widths (`cols`, returned by
# `topictable-topic-narrow`).
#
# The enclosing figure is the last figure before the table, when no other
# topic table lies between them and the figure's body holds a topic table's
# guard (`topictable-topic-holds`): its metadata is in the evaluated body,
# where the table's own layout is not. A figure the table only follows has
# no such body and takes no room.
#
# Going bottom-up from the innermost spanning topic column to the outermost,
# each group's height is the maximum of its topic value's height and the sum
# of its child groups' heights (plus row gutters). A group is marked fitting
# only when `gh + 0.01pt <= room` so rounding never produces an oversized
# unbreakable span. At outer distance `d >= 1` above the innermost spanning
# level, an outer group triggers an early break to stay whole only when the
# current page is already filled to at least `1 - (1 - f)^d` of `room`
# (`f = topic$keep_groups_min_fill`, so `f = 0` keeps every fitting outer
# group, `f = 1` keeps only innermost groups, and `f = 0.5` requires `0.5`,
# `0.75`, ...). For a group longer than a page whose wrapped topic value
# is taller than its opening or closing child unit, `tail-starts` and
# `head-ends` record minimal non-overlapping unbreakable suffix and prefix
# spans covering the value's height within the page, preventing short tails
# from shifting page breaks across passes.
#
# @param n_topic The number of topic columns.
# @param n_data The number of data columns.
# @param opts A `"topictable_options"` object controlling heading-line styling
#   and outer-group fill threshold (`topic$keep_groups_min_fill`).
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_keep_defs <- function(n_topic, n_data, opts = topictable_options()) {
  span_end_level <- if (n_data > 0) n_topic else n_topic - 1L
  heading_style <- .typst_heading_style_wrap(opts$topic$heading$font)
  heading_sep <- .typst_escape_inline(opts$topic$heading$sep)
  heading_align <- .typst_heading_align(opts)
  has_outer <- span_end_level > 1L
  min_fill_str <- .format_number(opts$topic$keep_groups_min_fill)
  c(
    "#let topictable-topic-holds(it) = if type(it) != content { false } else if it.func() == metadata {",
    "  it.at(\"label\", default: none) == <topictable-topic-nested>",
    "} else if it.has(\"children\") { it.children.any(topictable-topic-holds) } else if it.has(\"child\") {",
    "  topictable-topic-holds(it.child)",
    "} else if it.has(\"body\") { topictable-topic-holds(it.body) } else { false }",
    "#let topictable-topic-plan(form, avail, cols, line) = {",
    "  let n = topictable-topic-rows.len()",
    sprintf("  if form >= %d or cols == none { return none }", span_end_level),
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height == auto { return none }",
    sprintf("  let group-ends = topictable-topic-group-ends(topictable-topic-rows, %d)", n_topic),
    "  let any-multi = range(n).any(i => {",
    "    let s = topictable-topic-rows.at(i).at(0)",
    sprintf("    range(form, %d).any(level => s <= level + 1 and group-ends.at(i).at(level) - i > 1)", span_end_level),
    "  })",
    "  if not any-multi { return none }",
    "  let top-margin = topictable-topic-margin(\"top\", width, height)",
    "  let page-body = height - top-margin - topictable-topic-margin(\"bottom\", width, height)",
    "  let whole = cols.whole",
    "  let cells = cols.cells",
    "  let col-widths = cols.col-widths",
    "  let count = col-widths.len()",
    "  let head-rows = if cells != none { cells.head } else {",
    "    whole.children.filter(c => c.func() == table.header and c.at(\"level\", default: 1) == 1)",
    "  }",
    "  let zero-row = range(count).map(_ => table.cell(inset: 0pt)[])",
    "  let header-h = measure(width: avail, table(columns: col-widths, ..head-rows)).height",
    "  let gutter = calc.max(0pt, measure(width: avail, table(columns: col-widths, ..head-rows, ..zero-row)).height - header-h)",
    "  let base-room = page-body - header-h - gutter",
    "  let row-room = (base-room,) * n",
    "  if form > 0 {",
    "    let cur-room = base-room",
    "    let grp = 0",
    "    for (i, row) in topictable-topic-rows.enumerate() {",
    "      let (start, topics, _) = row",
    "      if start <= form {",
    "        grp += 1",
    sprintf("        let body = line(grp, %s", heading_style$open),
    sprintf(
      "          range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([%s]),",
      heading_sep
    ),
    sprintf("        %s)", heading_style$close),
    "        let lh = measure(width: avail, table(",
    "          columns: col-widths,",
    "          table.header(..zero-row),",
    sprintf("          table.cell(colspan: count, align: %s, body),", heading_align),
    "        )).height - gutter",
    "        cur-room = base-room - lh - gutter",
    "      }",
    "      row-room.at(i) = cur-room",
    "    }",
    "  }",
    "  let cap-h = 0pt",
    "  let figs = query(selector(figure).before(here()))",
    "  if figs.len() > 0 {",
    "    let fig = figs.last()",
    "    let cap = fig.at(\"caption\", default: none)",
    "    if cap != none and cap.func() == figure.caption and cap.at(\"position\", default: figure.caption.position) == top {",
    "      let prior-forms = query(selector(<topictable-topic-form>).after(fig.location()).before(here()))",
    "      if prior-forms.len() == 0 and topictable-topic-holds(fig.body) {",
    "        let cap-probe = figure(",
    "          kind: fig.at(\"kind\", default: auto),",
    "          supplement: fig.at(\"supplement\", default: figure.supplement),",
    "          numbering: fig.at(\"numbering\", default: figure.numbering),",
    "          caption: figure.caption(position: top, separator: cap.at(\"separator\", default: auto), cap.body),",
    "          gap: fig.at(\"gap\", default: figure.gap),",
    "          outlined: false,",
    "          block(height: 0pt),",
    "        )",
    "        cap-h = measure(width: avail, cap-probe).height",
    "      }",
    "    }",
    "  }",
    "  if cap-h > 0pt { row-room.at(0) = calc.max(0pt, row-room.at(0) - cap-h) }",
    sprintf("  let val-h = range(%d).map(level => {", n_topic),
    "    if level < form { return () }",
    "    let col = level - form",
    "    topictable-topic-values.at(level).map(v => measure(width: avail, table(",
    "      columns: col-widths,",
    "      table.header(..zero-row),",
    "      ..range(count).map(c => if c == col {",
    "        block(breakable: false, { set text(hyphenate: false); v })",
    "      } else {",
    "        table.cell(inset: 0pt)[]",
    "      }),",
    "    )).height - gutter)",
    "  })",
    if (n_data > 0) {
      c(
        sprintf("  let lead = (table.cell(inset: 0pt)[],) * (%d - form)", n_topic),
        "  let row-h = topictable-topic-rows.map(row => measure(width: avail, table(",
        "    columns: col-widths,",
        "    table.header(..zero-row),",
        "    ..lead,",
        "    ..row.at(2),",
        "  )).height - gutter)"
      )
    } else {
      c(
        sprintf("  let inner-col = %d - form", n_topic - 1L),
        "  let empty-h = measure(width: avail, table(",
        "    columns: col-widths,",
        "    table.header(..zero-row),",
        "    ..range(count).map(c => if c == inner-col { [] } else { table.cell(inset: 0pt)[] }),",
        "  )).height - gutter",
        sprintf(
          "  let row-h = topictable-topic-rows.map(row => if row.at(0) <= %d { val-h.at(%d).at(row.at(1).at(%d)) } else { empty-h })",
          n_topic, n_topic - 1L, n_topic - 1L
        )
      )
    },
    "  let cum-h = (0pt,)",
    "  for h in row-h { cum-h.push(cum-h.last() + h) }",
    sprintf("  let fits = range(%d).map(_ => (false,) * n)", n_topic),
    sprintf("  let head-ends = range(%d).map(_ => (none,) * n)", n_topic),
    sprintf("  let tail-starts = range(%d).map(_ => (none,) * n)", n_topic),
    "  let child-end = range(1, n + 1)",
    "  let child-h = row-h",
    "  let unit-end = range(1, n + 1)",
    "  let unit-h = row-h",
    if (has_outer) sprintf("  let min-fill = %s", min_fill_str),
    sprintf("  for level in range(form, %d).rev() {", span_end_level),
    "    let next-child-end = child-end",
    "    let next-child-h = child-h",
    "    let next-unit-end = unit-end",
    "    let next-unit-h = unit-h",
    if (has_outer) {
      c(
        sprintf("    let is-outer = level < %d", span_end_level - 1L),
        sprintf("    let req-fill = if is-outer { 1.0 - calc.pow(1.0 - min-fill, %d - level) } else { 0.0 }", span_end_level - 1L),
        "    let used = 0pt"
      )
    },
    "    for i in range(n) {",
    "      if topictable-topic-rows.at(i).at(0) > level + 1 { continue }",
    "      let g-end = group-ends.at(i).at(level)",
    "      let sub-h = 0pt",
    "      let cur = i",
    "      let first = true",
    "      while cur < g-end {",
    "        if not first { sub-h += gutter }",
    "        sub-h += child-h.at(cur)",
    "        cur = child-end.at(cur)",
    "        first = false",
    "      }",
    "      let vh = val-h.at(level).at(topictable-topic-rows.at(i).at(1).at(level))",
    "      let gh = calc.max(sub-h, vh)",
    "      let room = row-room.at(i)",
    "      let g-fits = gh + 0.01pt <= room",
    if (has_outer) {
      c(
        "      if g-fits and is-outer and used > 0pt and used + gutter + gh > room + 0.01pt {",
        "        if room <= 0pt or used + 0.01pt < req-fill * room {",
        "          g-fits = false",
        "        }",
        "      }",
        "      if is-outer {",
        "        if g-fits {",
        "          if used > 0pt and used + gutter + gh <= room + 0.01pt {",
        "            used += gutter + gh",
        "          } else {",
        "            used = gh",
        "          }",
        "        } else {",
        "          let u = i",
        "          while u < g-end {",
        "            let uh = unit-h.at(u)",
        "            if used > 0pt and used + gutter + uh <= room + 0.01pt {",
        "              used += gutter + uh",
        "            } else {",
        "              used = uh",
        "            }",
        "            u = unit-end.at(u)",
        "          }",
        "        }",
        "      }"
      )
    },
    "      fits.at(level).at(i) = g-fits",
    "      next-child-end.at(i) = g-end",
    "      next-child-h.at(i) = gh",
    "      if g-fits {",
    "        next-unit-end.at(i) = g-end",
    "        next-unit-h.at(i) = gh",
    "      } else {",
    "        let units = ()",
    "        let u = i",
    "        while u < g-end {",
    "          units.push((start: u, end: unit-end.at(u), h: unit-h.at(u)))",
    "          u = unit-end.at(u)",
    "        }",
    "        let tail-room = row-room.at(g-end - 1)",
    "        let best-t = none",
    "        if units.len() > 1 and vh > units.last().h + 0.01pt and vh + 0.01pt <= tail-room {",
    "          let suff-h = 0pt",
    "          for k in range(1, units.len()).rev() {",
    "            let cand = suff-h + (if k == units.len() - 1 { 0pt } else { gutter }) + units.at(k).h",
    "            if cand + 0.01pt > tail-room { break }",
    "            suff-h = cand",
    "            if suff-h + 0.01pt >= vh {",
    "              best-t = units.at(k).start",
    "              break",
    "            }",
    "          }",
    "          if best-t != none {",
    "            tail-starts.at(level).at(i) = best-t",
    "            next-unit-end.at(best-t) = g-end",
    "            next-unit-h.at(best-t) = suff-h",
    "          }",
    "        }",
    "        if units.len() > 1 and vh > units.first().h + 0.01pt and vh + 0.01pt <= room {",
    "          let pref-h = 0pt",
    "          let best-h = i",
    "          let lim = if best-t != none { best-t } else { g-end }",
    "          for k in range(units.len()) {",
    "            if units.at(k).end > lim { break }",
    "            let cand = pref-h + (if k == 0 { 0pt } else { gutter }) + units.at(k).h",
    "            if cand + 0.01pt > room { break }",
    "            pref-h = cand",
    "            best-h = units.at(k).end",
    "            if pref-h + 0.01pt >= vh { break }",
    "          }",
    "          if best-h > i and best-h < g-end {",
    "            head-ends.at(level).at(i) = best-h",
    "            next-unit-end.at(i) = best-h",
    "            next-unit-h.at(i) = calc.max(pref-h, vh)",
    "          }",
    "        }",
    "      }",
    "    }",
    "    child-end = next-child-end",
    "    child-h = next-child-h",
    "    unit-end = next-unit-end",
    "    unit-h = next-unit-h",
    "  }",
    "  (fits: fits, head-ends: head-ends, tail-starts: tail-starts, val-h: val-h, cum-h: cum-h, gutter: gutter)",
    "}"
  )
}

# The `head` and `line` Typst expressions passed to `topictable-topic-narrow`
# and `topictable-topic-plan`, reflecting whether the table asks for mark
# room and has marked heading lines.
#
# @param marked_lines Whether the heading lines have a mark.
# @param asks Whether the table asks for room for its marks.
# @returns A list with elements `head` and `line` (single strings of Typst
#   source).
# @keywords internal
.typst_topic_plan_args <- function(marked_lines, asks) {
  list(
    head = if (asks) "topictable-topic-head.with(claim: claim)" else "topictable-topic-head",
    line = if (marked_lines && asks) {
      "if claim { topictable-topic-line-claim } else { topictable-topic-plain }"
    } else {
      "topictable-topic-plain"
    }
  )
}

# The Typst source that writes a table with topic columns in a form: the
# call of the table's function (see `.typst_topic_builder()`) with what it
# has to be told first.
#
# * A table with a topic column shown as a column, or with heading lines
#   that have a mark, is called in a `context`. Its location is the table's
#   name (`id`), which `topictable-topic-mark` uses for each row's marker
#   and every heading line uses for its entry in the lines' state (removed
#   again after the table, see `.typst_topic_line_defs()`). With a topic
#   column, the context is where the rows that start a page are found
#   (`topictable-topic-starts`, for as many rows as the table has) and
#   passed to the builder (`starts: starts`) to split spanning cells at page
#   breaks.
# * A table that asks for room for its marks is called twice. The first call
#   is only measured for the width it has when nothing narrows it
#   (`topictable-topic-width`, see `.typst_topic_width_defs()`), with
#   functions that write plain spanning cells (no markers, no page splits,
#   nothing reading where it is laid out) and header cells and heading lines
#   that ask for the room of their marks. The second writes the table, with
#   the real functions; its header cells and heading lines ask too when the
#   measured table is no wider than the place the table is written in.
#
# The comparison is exact (`<= size.width`), with no slack either way: a
# fraction of a point short, Typst narrows a column and the marks no longer
# fit it; and a captioned figure measures its body at the full width and then
# lays it out again at exactly the measured width.
#
# Before the table, one element of metadata, which shows nothing, says what
# the table is and which form it has, for a program that asks
# (`query(<topictable-topic-form>)`): its caption, the layout asked for, and
# the names of the topic columns in the heading line and of those shown as
# columns.
#
# @param form The form: the number of topic columns in the heading line.
# @param n_topic The number of topic columns.
# @param marked_lines Whether the heading lines have a mark.
# @param asks Whether the table asks for room for its marks.
# @param rows The number of rows of the table.
# @param asked The layout asked for, one value per topic column or one for
#   all.
# @param caption The table's caption, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_call <- function(form, n_topic, marked_lines, asks, rows, asked, caption = NULL, topic_keep = TRUE) {
  columns <- form < n_topic
  marked_lines <- marked_lines && form > 0
  keep <- columns && topic_keep
  measured <- c(
    "topictable-topic-plain", "topictable-topic-plain",
    if (columns) "topictable-topic-claim" else "topictable-topic-plain",
    if (marked_lines) "topictable-topic-line-claim" else "topictable-topic-plain"
  )
  plan_args <- .typst_topic_plan_args(marked_lines, asks)
  written <- c(
    if (columns) "topictable-topic-first" else "topictable-topic-plain",
    if (columns) "topictable-topic-more" else "topictable-topic-plain",
    if (!columns) "topictable-topic-plain" else if (asks) "topictable-topic-head.with(claim: claim)" else "topictable-topic-head",
    if (!marked_lines) {
      "topictable-topic-plain"
    } else if (asks) {
      "topictable-topic-line.with(id, claim: claim)"
    } else {
      "topictable-topic-line.with(id)"
    },
    if (columns) c("starts: starts", "mark: topictable-topic-mark.with(id)", if (keep) "plan: plan")
  )
  # The table is named by the location of its context where its topic
  # cells or its marked heading lines need the name. A table that asks or
  # shows topic columns needs `size.width` from `layout` for width and
  # keep-together checks. Every topic table is wrapped in
  # `topictable-topic-guard` so placing one inside a cell of another stops
  # compilation.
  named <- columns || marked_lines
  measures <- asks || columns
  around <- if (measures) {
    c("#topictable-topic-guard(layout(size => context {", "}))")
  } else if (named) {
    c("#topictable-topic-guard(context {", "})")
  } else {
    c("#topictable-topic-guard({", "})")
  }
  c(
    around[[1]],
    if (named) "  let id = here()",
    if (columns) sprintf("  let starts = topictable-topic-starts(id, %d)", rows),
    # The room is claimed only where the claimed table fits, with no slack
    # either way: a fraction of a point short, Typst narrows the column and
    # the marks no longer fit it; and a captioned figure measures its body at
    # the full width, then lays it out again at exactly the measured width.
    if (asks) {
      c(
        "  let claim = topictable-topic-width(topictable-topic-table(",
        sprintf("    %d,", form),
        paste0("    ", measured, ","),
        "  )) <= size.width"
      )
    },
    if (columns) sprintf("  let cols = topictable-topic-narrow(%d, size.width, %s, %s)", form, plan_args$head, plan_args$line),
    if (keep) sprintf("  let plan = topictable-topic-plan(%d, size.width, cols, %s)", form, plan_args$line),
    .typst_topic_record(as.character(form), asked, caption),
    "  topictable-topic-table(",
    sprintf("    %d,", form),
    paste0("    ", written, ","),
    "  )",
    if (marked_lines) .typst_topic_line_done(),
    around[[2]]
  )
}

# The Typst source of the metadata that says what a table is and which form
# it has (see `.typst_topic_call()`).
#
# @param form The form, as Typst source: a number, or the name of the
#   variable that holds it.
# @inheritParams .typst_topic_call
# @returns One line of Typst source.
# @keywords internal
.typst_topic_record <- function(form, asked, caption = NULL) {
  sprintf(
    paste0(
      "  [#metadata((caption: %s, asked: %s, heading: topictable-topic-names.slice(0, %s),",
      " columns: topictable-topic-names.slice(%s)))<topictable-topic-form>]"
    ),
    if (is.null(caption)) "none" else .typst_string(caption),
    .typst_array(.typst_string(asked)), form, form
  )
}

# The Typst functions behind the "auto" topic layout, which finds the form
# of a table where the table is written: the first form, from every topic
# column a column on, that the table can be laid out in. Each further form
# has one more of the outermost topic columns in the heading line.
#
# A table with a topic column as a column is refused when the column is
# narrower than the longest word of its values, or when one of its values
# is taller than a page has room for (see `.typst_topic_column_defs()`).
# Both depend on the width Typst gives the column, so Typst is asked
# (`topictable-topic-form-fits`): a probe table with the columns of the form
# is measured in the width the table has. Its first row is the form's column
# header, as the table has it. A second row has the form's heading lines:
# in a block of no height a stack of them, and a block as tall as the
# tallest of them at the width they got. In the last row, each cell holds,
# in a block of no height, a stack of the cells of its column, which gives
# the column the width it has in the table itself (see
# `.typst_topic_width_defs()`), and each topic column has under it a block
# that sees the width the column got: a block taller than any page when the
# column is narrower than its longest word, and otherwise one as tall as the
# column's tallest value at that width. So the probe is as tall as the
# column header, the tallest
# heading line and the tallest row a page of the table can start with, and
# the form fits when that is no more than the page has between its margins;
# on a page of automatic height, when no column is too narrow.
#
# With heading lines this errs to one side only: the tallest line and the
# tallest value need not be of the same group, so a form can be passed over
# that would have been laid out, and never one taken that is refused. A
# table whose cells cannot be read one by one (a raw cell that is a
# `table.cell` of its own) is not probed, and takes the last form.
#
# Nothing here reads where anything was laid out: the form depends on the
# table's cells and on the width and the page it is written in, and on
# nothing the form changes.
#
# @param n_topic The number of topic columns.
# @param last The last form the table can take: the number of topic columns
#   that can be in the heading line.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_auto_defs <- function(n_topic, last) {
  c(
    "#let topictable-topic-tallest(width, bodies) = calc.max(0pt, ..bodies.map(body => measure(width: width, body).height))",
    "#let topictable-topic-form-fits(form, avail) = {",
    "  let whole = topictable-topic-table(",
    "    form, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain,",
    "  )",
    "  let cells = topictable-topic-cells(whole)",
    "  if cells == none { return false }",
    "  let count = cells.columns.len()",
    "  let word-widths = topictable-topic-words.map(words => topictable-topic-word-width(words))",
    "  let probe = table(",
    "    columns: whole.columns,",
    "    ..cells.head,",
    "    ..if cells.lines.len() > 0 {",
    "      (table.cell(colspan: count, stack(",
    "        block(height: 0pt, stack(..cells.lines)),",
    "        layout(size => block(height: topictable-topic-tallest(size.width, cells.lines))),",
    "      )),)",
    "    },",
    "    ..range(count).map(column => stack(",
    "      block(height: 0pt, stack(..cells.columns.at(column))),",
    sprintf("      ..if column < %d - form {", n_topic),
    "        (layout(size => {",
    "          let needed = word-widths.at(form + column)",
    "          if needed > size.width + 0.01pt { block(height: 1000000000pt) } else {",
    "            block(height: topictable-topic-tallest(size.width, topictable-topic-values.at(form + column).map(value => {",
    "              set text(hyphenate: false)",
    "              value",
    "            })))",
    "          }",
    "        }),)",
    "      },",
    "    )),",
    "  )",
    "  let tall = measure(width: avail, probe).height",
    "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
    "  if height == auto { return tall < 100000000pt }",
    "  let margins = topictable-topic-margin(\"top\", width, height) + topictable-topic-margin(\"bottom\", width, height)",
    "  tall <= height - margins + 0.01pt",
    "}",
    "#let topictable-topic-fitting(avail) = {",
    "  let form = 0",
    sprintf("  while form < %d and not topictable-topic-form-fits(form, avail) { form += 1 }", last),
    "  form",
    "}"
  )
}

# The Typst source that writes a table in the form found where it is written
# (see `.typst_topic_auto_defs()`), as `.typst_topic_call()` writes one in
# a form known beforehand.
#
# @param marked_lines Whether the heading lines have a mark.
# @param asks Whether the table asks for room for its marks.
# @param rows The number of rows of the table.
# @param caption The table's caption, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_topic_auto_call <- function(marked_lines, asks, rows, caption = NULL, topic_keep = TRUE) {
  plan_args <- .typst_topic_plan_args(marked_lines, asks)
  c(
    "#topictable-topic-guard(layout(size => context {",
    "  let form = topictable-topic-fitting(size.width)",
    "  let id = here()",
    sprintf("  let starts = topictable-topic-starts(id, %d)", rows),
    if (asks) {
      c(
        "  let claim = topictable-topic-width(topictable-topic-table(",
        "    form,",
        "    topictable-topic-plain,",
        "    topictable-topic-plain,",
        "    topictable-topic-claim,",
        sprintf("    %s,", if (marked_lines) "topictable-topic-line-claim" else "topictable-topic-plain"),
        "  )) <= size.width"
      )
    },
    sprintf("  let cols = topictable-topic-narrow(form, size.width, %s, %s)", plan_args$head, plan_args$line),
    if (topic_keep) sprintf("  let plan = topictable-topic-plan(form, size.width, cols, %s)", plan_args$line),
    .typst_topic_record("form", "auto", caption),
    "  topictable-topic-table(",
    "    form,",
    "    topictable-topic-first,",
    "    topictable-topic-more,",
    sprintf("    topictable-topic-head%s,", if (asks) ".with(claim: claim)" else ""),
    sprintf(
      "    %s,",
      if (!marked_lines) "topictable-topic-plain" else if (asks) "topictable-topic-line.with(id, claim: claim)" else "topictable-topic-line.with(id)"
    ),
    "    starts: starts,",
    "    mark: topictable-topic-mark.with(id),",
    if (topic_keep) "    plan: plan,",
    "  )",
    if (marked_lines) .typst_topic_line_done(),
    "}))"
  )
}

# The values a topic column can show again with the mark: those of the
# cells that are not a group's first and have something to show (a mark
# stands on its value's last line, and an empty value has none).
#
# @param values The column's escaped values, one per row.
# @param starts Whether each row starts a group of the column.
# @returns A character vector, each value once.
# @keywords internal
.typst_topic_repeat_values <- function(values, starts) {
  values <- values[!starts]
  unique(values[!.is_blank_string(values)])
}

# The words of texts, as a Typst array of content: what
# `topictable-topic-narrow` measures to see that a topic column is wide enough
# for its values. A word is what stands between spaces, tabs and line ends,
# where Typst can break a line; a no-break space keeps its words together
# here as it does there.
#
# @param texts Escaped texts: a column's cell texts.
# @returns A single string of Typst source; for no words at all, an empty
#   array.
# @keywords internal
.typst_topic_words <- function(texts) {
  words <- unlist(strsplit(texts, "[ \t\r\n\f\v]+"))
  .typst_content_array(words[nzchar(words)])
}

# The words of escaped texts styled with an optional `"topictable_options_font"`,
# as one Typst array of content.
#
# @param texts Escaped texts.
# @param font_opt Optional `"topictable_options_font"` object.
# @param bold_shorthand Logical scalar passed to `.typst_style_markup()`.
# @param omit_bold_false Logical scalar passed to `.typst_style_markup()`.
# @returns A single string of Typst source.
# @keywords internal
.typst_styled_words <- function(texts, font_opt = NULL, bold_shorthand = FALSE,
                                omit_bold_false = FALSE) {
  words <- unlist(strsplit(texts, "[ \t\r\n\f\v]+"))
  words <- words[nzchar(words)]
  if (length(words) == 0L) {
    return("()")
  }
  words <- .typst_style_markup(
    words,
    font_opt,
    bold_shorthand = bold_shorthand,
    omit_bold_false = omit_bold_false
  )
  .typst_content_array(words)
}

# The words of each column's header, styled with `font_opt` (default bold),
# one Typst array of content per column.
#
# @param names The column names.
# @param font_opt A `"topictable_options_font"` object (`opts$header$font`).
# @returns A character vector, one string of Typst source per name.
# @keywords internal
.typst_header_words <- function(names, font_opt = topictable_options_font(bold = TRUE)) {
  escaped <- typst_escape(names)
  out <- character(length(escaped))
  for (i in seq_along(escaped)) {
    out[[i]] <- .typst_styled_words(escaped[[i]], font_opt, bold_shorthand = TRUE)
  }
  out
}

# Texts as a Typst array of content, each text once.
#
# @param texts Escaped texts.
# @returns A single string of Typst source: `([a], [b],)`, or `()` for no
#   texts.
# @keywords internal
.typst_content_array <- function(texts) {
  texts <- unique(texts)
  if (length(texts) == 0) {
    return("()")
  }
  sprintf("(%s)", paste0("[", texts, "],", collapse = " "))
}

# The display text of each cell of a column, before any escaping.
#
# @param x A column.
# @returns A character vector, one element per cell.
# @keywords internal
.column_display_text <- function(x) {
  if (inherits(x, "POSIXt")) {
    .format_typst_cell(x)
  } else {
    vapply(seq_along(x), function(i) .format_typst_cell(x[i]), character(1))
  }
}

# A column's cells as Typst markup: each cell's display text, formatted on
# its own (formatting the column as a whole would give numbers a common
# number of decimals) and then escaped, whatever the column's type, so
# that a cell shows the characters of its text: the `-` of a text or of a
# date stays a hyphen-minus.
#
# A number is the exception when `minus_sign` is `TRUE`: in a numeric column
# (`is.numeric()`, the columns that are right-aligned by default) the `-` of a
# number's sign and of its exponent is written as the minus sign, U+2212, with
# the escape Typst markup has for a character by its number. Missing values
# display as empty cells when `na_text` is `NULL`, or as escaped `na_text`.
#
# @param x A column.
# @param raw Whether the column's cells are Typst markup already, written
#   as given.
# @param na_text Optional replacement string for `NA` cells, or `NULL`.
# @param minus_sign Whether to substitute `\-` with `\u{2212}` in numeric
#   columns (default `TRUE`).
# @returns A character vector, one element per cell.
# @keywords internal
.typst_column_text <- function(x, raw = FALSE, na_text = NULL, minus_sign = TRUE) {
  is_na <- is.na(x)
  text <- .column_display_text(x)
  if (raw) {
    if (!is.null(na_text) && any(is_na)) {
      text[is_na] <- typst_escape(na_text)
    }
    return(text)
  }
  text <- typst_escape(text)
  if (is.numeric(x) && isTRUE(minus_sign)) {
    text[!is_na] <- gsub("\\-", "\\u{2212}", text[!is_na], fixed = TRUE)
  }
  if (!is.null(na_text) && any(is_na)) {
    text[is_na] <- typst_escape(na_text)
  }
  text
}

# Items of Typst source as a Typst array.
#
# @param items A character vector of Typst source.
# @returns A single string: `(a, b,)`, or `()` for no items.
# @keywords internal
.typst_array <- function(items) {
  if (length(items) == 0) {
    return("()")
  }
  sprintf("(%s)", paste0(items, ",", collapse = " "))
}

# The values of a topic column as a heading line shows them. A line has the
# values of all the topic columns in it, outer to inner, joined by
# `topic$heading$sep`.
#
# A value with nothing to show is written as `missing_text` when it is
# missing and as `blank_text` when it is empty or only spaces. In a column, an
# empty cell under the column's name says that; in a line, an empty place
# between separators does not, and a line with nothing in it is not valid Typst
# strong text. The two differ so that a missing and an empty value, which
# are two groups, do not make two lines that read the same.
#
# @param name The escaped name of the topic column.
# @param values Its escaped values.
# @param labels Whether each value is preceded by the column's name.
# @param missing Whether each value is missing.
# @param label_sep Escaped separator between column name and value (default `": "`).
# @param missing_text Escaped text for missing values (default `"(missing)"`).
# @param blank_text Escaped text for blank values (default `"(blank)"`).
# @returns A character vector of Typst markup, one element per value.
# @keywords internal
.typst_topic_pieces <- function(name, values, labels, missing = rep(FALSE, length(values)),
                                label_sep = ": ", missing_text = "(missing)",
                                blank_text = "(blank)") {
  values[.is_blank_string(values)] <- blank_text
  values[missing] <- missing_text
  if (labels) sprintf("%s%s%s", name, label_sep, values) else values
}

# A topic column's distinct values as a Typst array of content cells, with
# blank values written as empty cells (`[]`) so they never take a lone
# continuation mark, and non-blank values styled with `font_opt` when given.
#
# @param text The column's distinct escaped cell texts.
# @param font_opt Optional `"topictable_options_font"` object (`opts$topic$column$font`).
# @param omit_bold_false Logical scalar passed to `.typst_style_markup()`.
# @returns A single string of Typst source: `([a], [],)`, or `()` for no
#   values.
# @keywords internal
.typst_topic_cell_values <- function(text, font_opt = NULL, omit_bold_false = TRUE) {
  text[.is_blank_string(text)] <- ""
  text <- .typst_style_markup(text, font_opt, omit_bold_false = omit_bold_false)
  .typst_array(.typst_cell(text))
}

# A Typst string literal.
#
# @param x A character vector.
# @returns Each element of `x` in double quotes, with its backslashes,
#   double quotes, line ends and tabs escaped.
# @keywords internal
.typst_string <- function(x) {
  x <- gsub("\\", "\\\\", x, fixed = TRUE)
  x <- gsub("\"", "\\\"", x, fixed = TRUE)
  x <- gsub("\r", "\\r", x, fixed = TRUE)
  x <- gsub("\n", "\\n", x, fixed = TRUE)
  x <- gsub("\t", "\\t", x, fixed = TRUE)
  sprintf("\"%s\"", x)
}

# Validate names on a column-named argument (`align`, `widths`): every element
# must be named (no blank or NA names), no column may be named more than once,
# and every name must refer to a data column in `cols`.
#
# @param arg_names The non-NULL `names()` vector of the argument.
# @param cols The valid data column names.
# @param arg The argument name (used in error messages and the error class).
# @param item Noun for each element in the partial-naming message (default
#   `"value"`).
# @returns `invisible(NULL)`.
# @keywords internal
validate_column_names <- function(arg_names, cols, arg, item = "value") {
  if (any(is.na(arg_names) | !nzchar(arg_names))) {
    topictable_abort(sprintf("`%s` must name every %s or none of them.", arg, item), arg)
  }
  dup <- unique(arg_names[duplicated(arg_names)])
  if (length(dup) > 0) {
    topictable_abort(
      sprintf("`%s` names column(s) more than once: %s", arg, paste(sQuote(dup), collapse = ", ")),
      arg
    )
  }
  unknown <- setdiff(arg_names, cols)
  if (length(unknown) > 0) {
    topictable_abort(
      sprintf("`%s` names column(s) that are not data columns: %s", arg, paste(sQuote(unknown), collapse = ", ")),
      arg
    )
  }
  invisible(NULL)
}

#' Resolve per-column Typst table alignment
#'
#' @param x A data.frame (the data columns only, i.e. with any `topic_cols`
#'   already removed).
#' @param align `NULL` to use the defaults (`numeric` for numeric columns,
#'   `other` for non-numeric columns, and `header_col_align` for leading
#'   `header_cols` columns when set), or the `align` argument: a character
#'   vector of `"left"`/`"right"`/`"center"`, either named by column or
#'   unnamed in column order. Unlike `widths`, a named `align` may omit data
#'   columns (omitted columns take the default), while unknown, duplicate,
#'   blank, or `NA` names are refused.
#' @param numeric Default horizontal alignment for numeric columns (`NULL` maps
#'   to `"auto"`).
#' @param other Default horizontal alignment for non-numeric columns (`NULL`
#'   maps to `"auto"`).
#' @param header_cols Integer count of leading row-header data columns.
#' @param header_col_align Optional default horizontal alignment for leading
#'   `header_cols` columns (`NULL` keeps `numeric`/`other`).
#' @returns A character vector of Typst alignment keywords, one per column
#'   of `x`.
#' @noRd
resolve_typst_align <- function(x, align = NULL, numeric = "right", other = "left",
                                header_cols = 0L, header_col_align = NULL) {
  cols <- names(x)
  num_def <- if (is.null(numeric)) "auto" else numeric
  oth_def <- if (is.null(other)) "auto" else other
  default <- vapply(x, function(col) if (is.numeric(col)) num_def else oth_def, character(1))
  if (header_cols > 0L && !is.null(header_col_align)) {
    default[seq_len(min(header_cols, length(default)))] <- header_col_align
  }
  if (is.null(align)) {
    return(unname(default))
  }
  if (!is.character(align)) {
    topictable_abort("`align` values must be \"left\", \"right\", or \"center\".", "align")
  }
  align_names <- names(align)
  if (!is.null(align_names)) {
    validate_column_names(align_names, cols, "align")
  } else if (length(align) != length(cols)) {
    topictable_abort("`align` must be named, or the same length as the number of (non-topic) columns.", "align")
  }
  if (!all(align %in% c("left", "right", "center"))) {
    topictable_abort("`align` values must be \"left\", \"right\", or \"center\".", "align")
  }
  if (!is.null(align_names)) {
    default[align_names] <- align
    return(unname(default))
  }
  unname(align)
}

# Whether a data frame's column holds several columns: a data frame, or a
# matrix or array with other than one value per row.
.is_multi_column <- function(x) {
  is.data.frame(x) || (length(dim(x)) > 1L && prod(dim(x)[-1L]) != 1)
}

# Cells' display text: NA becomes empty (Typst renders an empty cell, as
# `knitr::kable()` does for NA by default), everything else via `format()`.
# Columns are formatted one cell at a time, so that numbers do not pad each
# other with zeros, except date-times: `format()` drops the time of a value at
# midnight unless it sees the column's other times.
.format_typst_cell <- function(x) {
  out <- format(x, trim = TRUE, justify = "none")
  out[is.na(x)] <- ""
  out
}

# `#table(...)` column spec cells: `[label]`, `[label], colspan: n` is not
# how Typst positional table cells take extra arguments -- a colspan needs
# `table.cell(colspan: n)[label]`.
.typst_cell <- function(label) {
  sprintf("[%s]", label)
}

#' Resolve per-column Typst column widths
#'
#' @param x A data.frame (the data columns only).
#' @param widths `NULL` for Typst's automatic widths, or the `widths`
#'   argument: Typst track sizes (`"auto"`, a length such as `"3cm"`,
#'   `".5in"`, or `"40%"`, or a fraction such as `"2fr"`), either all named
#'   by column (each column once, no other names) or none named, in column
#'   order. Unlike `align`, a named `widths` must name every data column once
#'   (no data column may be omitted).
#' @param n_lead The number of columns written before the data columns
#'   (topic columns shown as columns); each takes its automatic width.
#' @returns The Typst `columns:` value: the number of columns when `widths`
#'   is `NULL`, otherwise a Typst array of track sizes.
#' @noRd
resolve_typst_widths <- function(x, widths = NULL, n_lead = 0L) {
  cols <- names(x)
  if (is.null(widths)) {
    return(as.character(length(cols) + n_lead))
  }
  if (!is.character(widths)) {
    topictable_abort("`widths` must be a character vector of Typst track sizes.", "widths")
  }
  if (length(cols) == 0) {
    topictable_abort(
      "`widths` cannot be set on a table whose every column is a topic column.",
      "widths"
    )
  }
  width_names <- names(widths)
  if (!is.null(width_names)) {
    validate_column_names(width_names, cols, "widths", item = "width")
    missing_cols <- setdiff(cols, width_names)
    if (length(missing_cols) > 0) {
      topictable_abort(
        sprintf("`widths` is missing an entry for column(s): %s", paste(sQuote(missing_cols), collapse = ", ")),
        "widths"
      )
    }
    widths <- widths[cols]
  } else if (length(widths) != length(cols)) {
    topictable_abort("`widths` must be named, or the same length as the number of (non-topic) columns.", "widths")
  }
  valid <- !is.na(widths) & grepl("^(auto|([0-9]+(\\.[0-9]+)?|\\.[0-9]+)(pt|mm|cm|in|em|%|fr))$", widths)
  if (!all(valid)) {
    topictable_abort(
      sprintf(
        paste(
          "`widths` values must be Typst track sizes (\"auto\", a length such as \"3cm\", \".5in\",",
          "or \"40%%\", or a fraction such as \"2fr\"): %s"
        ),
        paste(sQuote(widths[!valid]), collapse = ", ")
      ),
      "widths"
    )
  }
  sprintf("(%s,)", paste(c(rep("auto", n_lead), unname(widths)), collapse = ", "))
}

#' Resolve the number of leading row-header columns
#'
#' @param x A data.frame (the data columns only).
#' @param header_cols `NULL` (none), or the `header_cols` argument: the
#'   number of leading data columns that label their rows.
#' @returns A single integer, `0` when there are none.
#' @noRd
resolve_typst_header_cols <- function(x, header_cols = NULL) {
  if (is.null(header_cols)) {
    return(0L)
  }
  ok <- is.numeric(header_cols) && length(header_cols) == 1 && !is.na(header_cols) &&
    header_cols == round(header_cols) && header_cols >= 0 && header_cols < ncol(x)
  if (!ok) {
    if (ncol(x) == 0) {
      topictable_abort(
        "`header_cols` cannot be set on a table whose every column is a topic column.",
        "header_cols"
      )
    }
    topictable_abort(
      sprintf(
        "`header_cols` must be a single whole number from 0 to %d (one less than the number of (non-topic) columns).",
        ncol(x) - 1L
      ),
      "header_cols"
    )
  }
  as.integer(header_cols)
}

# Match a validated `options$topic$layout` value against `topic_cols`,
# checking names/length and outer-to-inner `"header"`-before-`"column"` order.
#
# @param layout Character vector already validated by
#   `.validate_topic_layout_option()`.
# @param topic_cols The topic columns, outer to inner.
# @returns A character vector of length `length(topic_cols)` with one value
#   per topic column.
# @keywords internal
.resolve_topic_layout_for_cols <- function(layout, topic_cols = character(0)) {
  n_topic <- length(topic_cols)
  layout_names <- names(layout)
  err_class <- c("topic_layout", "layout", "options")
  if (!is.null(layout_names)) {
    unknown <- setdiff(layout_names, topic_cols)
    if (length(unknown) > 0L) {
      topictable_abort(
        sprintf(
          "`topic_layout` names column(s) that are not topic columns: %s",
          paste(sQuote(unknown), collapse = ", ")
        ),
        err_class
      )
    }
    missing_cols <- setdiff(topic_cols, layout_names)
    if (length(missing_cols) > 0L) {
      topictable_abort(
        sprintf(
          "`topic_layout` is missing an entry for topic column(s): %s",
          paste(sQuote(missing_cols), collapse = ", ")
        ),
        err_class
      )
    }
    layout <- unname(layout[topic_cols])
  } else if (length(layout) == 1L) {
    layout <- rep(layout, n_topic)
  } else if (length(layout) != n_topic) {
    topictable_abort(
      sprintf(
        "`topic_layout` must be a single value, or one value for each of the %d topic column(s), named or in their order.",
        n_topic
      ),
      err_class
    )
  }
  if (n_topic > 1L && !all(layout == "auto")) {
    in_line <- layout == "header"
    misplaced <- which(in_line[-1L] & !in_line[-n_topic]) + 1L
    if (length(misplaced) > 0L) {
      topictable_abort(
        sprintf(
          paste(
            "`topic_layout` puts the topic column %s in the heading line and %s, which is outside it, in a",
            "column: only the outermost topic columns can be in the heading line (\"header\" values first, then",
            "\"column\")."
          ),
          sQuote(topic_cols[[misplaced[[1L]]]]), sQuote(topic_cols[[misplaced[[1L]] - 1L]])
        ),
        err_class
      )
    }
  }
  layout
}

#' Resolve the caption that names a table in its compile errors
#'
#' @param caption `NULL`, `NA`, or the table's caption (a single string with
#'   visible text).
#' @returns The caption as a single string, or `NULL` when the table has
#'   none (`NULL` or `NA`).
#' @noRd
resolve_typst_caption <- function(caption = NULL) {
  if (is.null(caption)) {
    return(NULL)
  }
  if (!is.atomic(caption) || length(caption) != 1L ||
    !(is.character(caption) || is.factor(caption) || is.na(caption))) {
    topictable_abort("`caption` must be a single string.", "caption")
  }
  caption <- as.character(caption)
  if (is.na(caption)) {
    return(NULL)
  }
  if (.is_blank_string(caption)) {
    topictable_abort("`caption` must have visible text; use NULL or NA for no caption.", "caption")
  }
  caption
}

#' Create a Typst, LaTeX or HTML table with optional repeating topic values
#'
#' Validates a data frame and its table settings and returns a
#' `"topic_table"` object. Formatting or knitting the object writes it as
#' Typst, LaTeX or HTML; what is described here is the Typst output, and
#' [format.topic_table()] says how the others differ from it. In Typst, the
#' object is a `#table(...)` whose column header repeats
#' (`table.header(repeat: true, ...)`) on every page the table continues
#' onto. A rule (`table.hline()`) closes the column header, so it repeats
#' with it under the header on every page, and another ends the table: the
#' rules frame the data. Without `topic_cols`, this is an ordinary
#' repeating-header table.
#'
#' With `topic_rule = TRUE` (the `topic$rule$show` option), a horizontal
#' rule (`table.hline()`) is also
#' drawn above every row after the first that starts a group of a topic
#' column, from that topic column to the table's right edge (and across the
#' full width, above the heading line, when the group starts in a topic
#' column shown in the heading line). An outer topic change therefore draws
#' a rule across all inner columns, while an inner topic change draws a
#' shorter rule stopping at the edge of the continuing outer topic column.
#' The first row has no extra rule because the rule under the column header
#' is already above it.
#'
#' When `topic_cols` is non-empty, the values of those columns are printed
#' once for each group of rows that shares them, and again at the top of
#' each page the group continues onto. The rows of each topic group must be
#' contiguous (every distinct combination of the first `k` topic columns,
#' outer to inner, must form a single run of rows, with consecutive `NA` and
#' `NaN` values forming one missing group); the groups may appear in any
#' order, and the check does not depend on locale. A topic column is shown
#' in one of two places, and `topic_layout` says which, for all the topic
#' columns at once or for each (or leaves it to the table, with `"auto"`;
#' see below):
#'
#' * `"column"` (the default) keeps the topic column as a column, at the
#'   left of the table and left-aligned, as the LaTeX package
#'   [topiclongtable](https://ctan.org/pkg/topiclongtable) does. A
#'   group's cell spans its rows (`table.cell(rowspan: n, ...)`) from the
#'   group's first row down to its last row, splitting at page (or page
#'   column) breaks so a new span starts at the top of each page the group
#'   continues onto, showing the value followed by the continuation mark
#'   ("S001 (continued)") where the mark has room; see below. An outer
#'   topic's cell spans its inner groups. Where Typst has to narrow a topic
#'   column, its values wrap, between words (a topic value is not
#'   hyphenated), over the height of the group's spanning rows rather than
#'   stretching a single row (when every column is a topic column, the
#'   innermost topic column keeps one cell per row so every row has a
#'   marker). A topic value is kept in one piece on one page. The
#'   table is refused, with a Typst compile error that names the table (by
#'   its caption) and the column, when a topic value is taller than a page
#'   has room for, or when a topic column is narrower than the longest word
#'   of its values: give the table more width, shorten the values, or move
#'   topic columns to the heading line. The words are measured as the
#'   table's body shows them, so a rule of the document for the column
#'   header's row (bold, a larger size) does not change whether a column is
#'   wide enough for its values; the `"auto"` layout measures them the same
#'   way. A rule for a body row by its number is not taken into account
#'   beyond the first: the words are measured as the table's first row
#'   under the column header shows them (row 1, or row 2 under a heading
#'   line). So a rule that makes that row's text wider
#'   (`#show table.cell.where(y: 1): set text(size: 14pt)`) can refuse a
#'   table whose values fit, or stop an `"auto"` table, and one for another
#'   row is not checked; style rows by something other than their number,
#'   or put the topic column in the heading line (a topic column takes no
#'   `widths` value).
#' * `"header"` puts the topic column in the heading line: one line above
#'   the group's rows with the values of all the topic columns that are in
#'   it, outer to inner, separated by ", " and left-aligned, as a repeating
#'   header row (`table.header(level = 2, ...)`) spanning the table's
#'   columns. These topic columns take no width of their own. A value with
#'   nothing to show is written "(missing)" when it is missing and "(blank)"
#'   when it is empty, as an empty place in a line says nothing (in a
#'   column, an empty cell does). Repeated at the top of a page the group
#'   continues onto, the line ends with the continuation mark, once ("Part:
#'   A, Subject: S001 (continued)"), where the mark has room; see below. A
#'   heading line is never left alone at the bottom of a page -- Typst keeps
#'   a `table.header` row with at least the row after it, verified against a
#'   render long enough to force the break. A heading line is never refused,
#'   and that is its limit: Typst lays it out like any header row, so a word
#'   in it wider than the table runs over the table's edge, and a line so
#'   tall that it leaves no room for a row under it on a page runs off the
#'   page.
#'
#' The continuation mark (`topic$continued`, flattened as `topic_continued`)
#' is `"(continued)"` by default. Supply another single string with visible
#' text, or `NA` for no mark: a repeated value is then the value
#' alone. Empty or blank strings are refused. The mark costs a table nothing:
#' with the mark every row is as tall, and every page holds the same rows, as
#' without it, and no table
#' is refused because of it. (The last point below has the one exception to
#' the rows, in a document with rules for rows by their number.)
#'
#' * A repeat shows the mark only where that adds no line: where the text
#'   with the mark takes no more lines, in the width the text has, than the
#'   text alone. Elsewhere the repeat is the text alone. A topic value with
#'   nothing to show (missing or empty) has no line for a mark, and its
#'   repeat in a column is as empty as it is.
#' * A table with room for its marks gives it to them. Where the table is no
#'   wider than the place it is written in also when each topic column is as
#'   wide as its widest marked value, and each heading line has the width of
#'   its marked text, the columns get those widths, on every page, and every
#'   repeat has its mark. A table that would have to narrow a column for
#'   that is laid out as it is without a mark. So is a table that gives a
#'   column a share of its width (a `widths` value such as `"40%"` or
#'   `"2fr"`), in which a mark is shown where it happens to fit. The room is
#'   given to all of a table's marks or to none.
#' * Whether a table has that room is judged with the column header in its
#'   row, with every heading line in the row of the first one, and with
#'   every other cell in the first row under the column header. So a rule of
#'   the document for the column header's row (`#show
#'   table.cell.where(y: 0): strong`) is taken as it applies, and a rule for
#'   a row further down by the row's number (every other row, or the last
#'   one) is not. That is the limit of the judgment, and what it costs
#'   depends on what such a rule does to the width of a cell. Where the
#'   cells are narrower in their rows than they would be in the first one,
#'   a table with room can go without asking for it, and repeats are shown
#'   without their mark. Where they are wider, a table can ask for room it
#'   has not: Typst then narrows its columns as it does those of any table
#'   wider than its place, and a cell can wrap that does not without the
#'   mark. Nothing is refused or runs out of the table in either case;
#'   `topic_continued = NA` keeps the layout from depending on it.
#'
#' Topic columns and the mark cost compile time, and how much depends on
#' the Typst version, the machine and the table. Of a long listing, a table
#' with its topic columns as columns has been measured at one and a half to
#' three times the compile time of the same cells in a plain table, and
#' with the default mark at two to three times: about 1.6 and 2.2 times
#' under Typst 0.15.1, and from 1.7 and 2.1 to 2.8 and 3.1 times under
#' Typst 0.14.2. The mark's part is that a table that asks for room is
#' measured once more in each of the passes in which Typst lays a document
#' out. With every topic column in the heading line the table takes about
#' as long as a plain table, and with the mark one and a half to two times
#' as long, under either version. A short table differs less.
#' `topic_continued = NA` avoids the mark's part.
#'
#' The three forms this gives:
#'
#' * every topic column a column: `"column"` (the default);
#' * every topic column in the heading line: `"header"`. The table then
#'   needs at least one column that is not a topic column;
#' * the outermost topic columns in the heading line and the others as
#'   columns, for a table too wide to give every topic column a column: one
#'   value for each topic column, in their order or named by them, such as
#'   `c("header", "column")` or `c(Part = "header", Subject = "column")`.
#'   Only the outermost topic columns can be in the heading line (the
#'   `"header"` values come first); anything else is an error. Under each
#'   new heading line the columns' groups start again, and on a page the
#'   table continues onto both the heading line and the columns' values are
#'   repeated, each with the mark where it has room.
#'
#' A table with topic columns shown as columns finds the rows that start a
#' page from where its rows were laid out. For that it writes one element of
#' metadata for each of its rows, which shows nothing: it has the label
#' `<topictable-topic-row>`, and as its value a dictionary of the `table` it
#' is of (the location the table is written at) and the number of its
#' `row`. So a document's own `query(metadata)` finds one such element for
#' each row of each of these tables among its own metadata. A table reads
#' only the elements of its own rows: a table in a page header, the same
#' table printed twice, and other metadata with that label do not change
#' what it repeats.
#'
#' A heading line repeated at the top of a page finds out that it is a
#' repeat from a Typst state (`"topictable-topic-line-shown"`), which holds
#' for each table being laid out the group of its line laid out last; a
#' table is named there as its rows' markers name it, and removes its entry
#' after its last row. So the heading lines of another table laid out in
#' between, such as a table with heading lines in the page header or
#' footer, do not change which of a table's lines have the mark.
#'
#' Three places a table with topic columns can be written in have limits of
#' their own:
#'
#' * Inside a cell of another topic table, a topic table is not supported
#'   and stops Typst compilation with the error `"topictable: a topic table
#'   cannot be placed inside a cell of another topic table"`. A plain Typst
#'   table (without `topic_cols`) inside a topic table's cell, and a topic
#'   table inside a plain table's cell, are allowed.
#' * In a cell of a plain table's column of automatic width, a topic
#'   table's repeats have no mark: the cell has no width of its own for the
#'   table to ask room for its marks in, so the table asks for none (see
#'   above).
#' * In the page footer, a table with a topic column shown as a column is
#'   refused as having a value too tall for the page: the room for a value
#'   is measured from where its cell is down to the page's bottom margin,
#'   and the footer lies below that margin. Put the topic columns of a table
#'   in the footer in the heading line (`"header"`).
#'
#' `"auto"`, for all the topic columns of a table at once, leaves the choice
#' among those forms to the table, when it is compiled. Every topic column
#' is a column where the table can be laid out that way; otherwise the
#' outermost topic column is in the heading line, then the next one too,
#' until the table can be laid out or every topic column is in the line. So
#' an `"auto"` table is never refused for a topic column: not for one
#' narrower than a word of its values, and not for a value taller than the
#' page. It is the table that the layout of the form it took gives, with
#' the same mark, labels and widths.
#'
#' * The form is found from the widths Typst gives the table's columns in
#'   the place the table is written in, so the same table can take another
#'   form on a wider page, and each table of a document finds its own.
#' * Where a form has heading lines, it is tried with its tallest line and
#'   its tallest value together, whichever groups they belong to. So a
#'   table can have one topic column more in the heading line than it
#'   strictly needed, and never one fewer.
#' * A table whose every column is a topic column keeps the innermost one
#'   a column, and can still be refused for it. A table with a raw column
#'   whose cells are `table.cell`s of their own cannot be read cell by
#'   cell, and puts every topic column in the heading line.
#' * The heading line's own limit, above, remains.
#' * `"auto"` for some topic columns with another layout for others is an
#'   error.
#' * Finding the form costs compile time: a long listing takes about a
#'   fifth longer with `"auto"` than with the layout it ends in, and about
#'   a third longer where two forms had to be tried first (measured under
#'   Typst 0.14.2 and 0.15.1).
#'
#' Every table with topic columns says which form it has in one element of
#' metadata, which shows nothing and which a program can ask for
#' (`query(<topictable-topic-form>)` in Typst): a dictionary of the table's
#' `caption` (`none` without one), the layout `asked` for, and the names of
#' the topic columns in the `heading` line and of those shown as `columns`.
#' The table's label is not in it: the table is not given its label (Quarto
#' writes the label, with the figure around the table), so two tables with
#' the same caption, or without one, are told apart by their order in the
#' document.
#'
#' Cell text is escaped (see [typst_escape()]), so a cell shows the
#' characters of its text, and column names, in the column header and in
#' the heading line, are escaped like cell text. A number is the exception:
#' in a cell of a numeric column (`is.numeric()`, the columns that are
#' right-aligned by default), the `-` of the number's sign and of its
#' exponent is written as the minus sign, U+2212. That goes by the column's
#' type, not by how a text reads: the `-` of a column of text, of a factor,
#' of a date or a date-time, of a column name and of the continuation mark
#' stays a hyphen-minus. A numeric topic column is a numeric column, and
#' its values have the minus sign in their column and in the heading line.
#'
#' Each cell is written as [format()] shows its value alone, so numbers in a
#' column can differ in their number of decimals and large or small ones can
#' be in scientific notation. Give a column that is already text (from
#' [formatC()], for example) for control over this, with `align` to keep it
#' right-aligned. Date-times are formatted as a column, so all of them show a
#' time when any does.
#'
#' @param x A `data.frame` (including tibbles and `grouped_df` objects) with a
#'   distinct name for every column and no matrix or data frame columns, or an
#'   existing `"topic_table"` object whose arguments and options are to be
#'   overridden.
#' @param topic_cols Character vector of column names (outer to inner) whose
#'   values group the rows and repeat on each page, or `character(0)` (the
#'   default for `data.frame`) for an ordinary table. For a `grouped_df`,
#'   `NULL` (the default) uses the grouping variables from `attr(x, "groups")`,
#'   and an explicit `topic_cols` overrides them. Rows belonging to each topic
#'   group (every combination of the first `k` topic columns, outer to inner)
#'   must be contiguous; groups may appear in any order.
#' @param caption The table's caption (a single string with visible text),
#'   or `NULL` or `NA` for no caption. Empty or blank strings are refused.
#'   It is not written with the table (Quarto's crossref wrapper has it); it
#'   names the table in the compile errors that refuse it and in its
#'   `<topictable-topic-form>` metadata.
#' @param align `NULL` (numeric data columns right-aligned, everything else
#'   left), or a character vector of `"left"`, `"right"`, or `"center"` for
#'   the data columns (the columns not in `topic_cols`), either named by
#'   column or unnamed in column order. Unlike `widths`, a named `align` may
#'   omit data columns (omitted columns take the default), while unknown,
#'   duplicate, blank, or `NA` names are refused.
#' @param widths `NULL` (Typst's automatic column widths), or a character
#'   vector of Typst track sizes (`"auto"`, a length such as `"3cm"`,
#'   `".5in"`, or `"40%"`, or a fraction such as `"2fr"`) for the data
#'   columns, either all named by column or none named, in column order.
#'   Unlike `align`, a named `widths` must name every data column once (no
#'   data column may be omitted).
#' @param header_cols `NULL` or `0` (none), or the number of leading data
#'   columns that label their rows; a vertical rule (`table.vline()`)
#'   separates them from the other columns.
#' @param raw_cols Character vector of data column names whose cells are
#'   already Typst markup (for example `"$r^2$"`); they are written as
#'   given, not escaped, so the caller escapes any literal text in them.
#' @param options `NULL` (use the session default from
#'   `getOption("topictable.options")`, or package defaults; for an existing
#'   `"topic_table"`, keep its stored options), a [topictable_options()]
#'   object (replaces the session/stored options verbatim), or a plain named
#'   list (deep-merged onto the session/stored options). Presentation options
#'   such as `topic$layout`, `topic$labels`, `topic$continued`,
#'   `topic$rule$show`, and `topic$keep_groups` live here and can also be
#'   passed in flattened form via `...`. The page and figure options are not
#'   kept with a table: [topic_table_page_open()] and [typst_figure_rules()]
#'   take them; given in `...` here they are an error.
#'
#'   For an existing `"topic_table"`, the table is made again from its data
#'   and the `align`, `widths` and `header_cols` it was first given (not
#'   fields of the object edited since), with the arguments and options of
#'   this call in their place. A per-column `topic$layout` must match the
#'   new `topic_cols`: give `topic_layout` with a changed `topic_cols`.
#' @param ... For `topic_table.data.frame()` and `topic_table.topic_table()`,
#'   flattened option overrides routed like [topictable_options()] (for
#'   example `topic_layout = "header"`, `topic_labels = TRUE`,
#'   `topic_continued = NA`, `topic_rule = TRUE`, `topic_keep_groups = FALSE`),
#'   taking precedence over `options`. Arguments after `...` must be given by
#'   their full names. For `topic_table.grouped_df()`,
#'   additional arguments passed to `topic_table.data.frame()`. Unused by
#'   `topic_table.default()`.
#' @returns An object of class `"topic_table"`: a list holding `x`, its
#'   resolved settings, and its frozen `"topictable_options"` object
#'   (`options`).
#' @examples
#' d <- data.frame(
#'   Subject = c("S01", "S01", "S02"),
#'   Time = c(0, 1, 0),
#'   Value = c(1.2, 3.4, 5.6)
#' )
#' tbl <- topic_table(d, topic_cols = "Subject")
#' head(format(tbl))
#' @export
topic_table <- function(x, ...) {
  UseMethod("topic_table")
}

#' @rdname topic_table
#' @export
topic_table.data.frame <- function(x, topic_cols = character(0), ...,
                                   caption = NULL, align = NULL, widths = NULL,
                                   header_cols = NULL, raw_cols = character(0),
                                   options = NULL) {
  if (!is.data.frame(x)) {
    topictable_abort("`x` must be a data.frame.", "data_frame")
  }
  if (ncol(x) == 0) {
    topictable_abort("`x` must have at least one column.", "data_frame")
  }
  if (anyNA(names(x)) || !all(nzchar(names(x)))) {
    topictable_abort("`x` must have a name for every column.", "data_frame")
  }
  if (anyDuplicated(names(x))) {
    dup <- unique(names(x)[duplicated(names(x))])
    topictable_abort(
      sprintf("`x` has duplicate column name(s): %s", paste(sQuote(dup), collapse = ", ")),
      "data_frame"
    )
  }
  nested <- names(x)[vapply(x, .is_multi_column, logical(1))]
  if (length(nested) > 0L) {
    topictable_abort(
      sprintf(
        "`x` has column(s) that hold several columns (a matrix or a data frame): %s; make each one a column of its own.",
        paste(sQuote(nested), collapse = ", ")
      ),
      "data_frame"
    )
  }
  topic_cols <- validate_topic_cols(x, topic_cols)
  caption <- resolve_typst_caption(caption)
  if (is.null(raw_cols)) {
    raw_cols <- character(0)
  }
  if (!is.character(raw_cols) || anyNA(raw_cols)) {
    topictable_abort("`raw_cols` must be a character vector without missing values.", "raw_cols")
  }
  # The page wrapper and the figure rules read the page and figure options
  # where they are called; a table does not keep them.
  opts <- .resolve_call_options(options, list(...), disallowed = c("page", "figure"))
  topic_layout <- .resolve_topic_layout_for_cols(opts$topic$layout, topic_cols)
  n_topic <- length(topic_cols)
  form <- sum(topic_layout == "header")
  data_cols <- setdiff(names(x), topic_cols)
  n_data <- length(data_cols)
  if (form > 0L && n_topic - form + n_data == 0L) {
    topictable_abort(
      "`topic_layout = \"header\"` needs at least one column that is not a topic column.",
      c("topic_layout", "layout", "options")
    )
  }
  bad_raw <- setdiff(raw_cols, data_cols)
  if (length(bad_raw) > 0) {
    topictable_abort(
      sprintf("`raw_cols` names column(s) that are not data columns: %s", paste(sQuote(bad_raw), collapse = ", ")),
      "raw_cols"
    )
  }
  align_arg <- align
  widths_arg <- widths
  header_cols_arg <- header_cols
  header_cols <- resolve_typst_header_cols(x[data_cols], header_cols)
  align <- resolve_typst_align(
    x[data_cols],
    align,
    numeric = opts$align$numeric,
    other = opts$align$other,
    header_cols = header_cols,
    header_col_align = opts$header$column$align$horizontal
  )
  if (!is.null(widths)) {
    resolve_typst_widths(x[data_cols], widths)
    widths <- if (!is.null(names(widths))) unname(widths[data_cols]) else unname(widths)
  }
  structure(
    list(
      x = x,
      topic_cols = topic_cols,
      caption = caption,
      align = align,
      widths = widths,
      header_cols = header_cols,
      raw_cols = unique(raw_cols),
      options = opts
    ),
    input = list(
      align = align_arg,
      widths = widths_arg,
      header_cols = header_cols_arg
    ),
    class = "topic_table"
  )
}

#' @rdname topic_table
#' @export
topic_table.grouped_df <- function(x, topic_cols = NULL, ...) {
  if (is.null(topic_cols)) {
    groups <- attr(x, "groups")
    topic_cols <- if (is.data.frame(groups)) {
      setdiff(names(groups), ".rows")
    } else {
      character(0)
    }
  }
  class(x) <- setdiff(class(x), "grouped_df")
  attr(x, "groups") <- NULL
  topic_table.data.frame(x, topic_cols = topic_cols, ...)
}

#' @rdname topic_table
#' @export
topic_table.topic_table <- function(x, topic_cols = NULL, ...,
                                    caption = NULL, align = NULL, widths = NULL,
                                    header_cols = NULL, raw_cols = NULL,
                                    options = NULL) {
  input <- attr(x, "input")
  if (missing(topic_cols)) {
    topic_cols <- x$topic_cols
  }
  if (missing(caption)) {
    caption <- x$caption
  }
  if (missing(align)) {
    align <- if (is.list(input)) input$align else x$align
  }
  if (missing(widths)) {
    widths <- if (is.list(input)) input$widths else x$widths
  }
  if (missing(header_cols)) {
    header_cols <- if (is.list(input)) {
      input$header_cols
    } else if (identical(x$header_cols, 0L)) {
      NULL
    } else {
      x$header_cols
    }
  }
  if (missing(raw_cols)) {
    raw_cols <- x$raw_cols
  }
  base_opts <- as_topictable_options(options, .base = x$options)
  topic_table.data.frame(
    x$x,
    topic_cols = topic_cols,
    caption = caption,
    align = align,
    widths = widths,
    header_cols = header_cols,
    raw_cols = raw_cols,
    options = base_opts,
    ...
  )
}

#' @rdname topic_table
#' @export
topic_table.default <- function(x, ...) {
  topictable_abort("`x` must be a data.frame.", "data_frame")
}

#' Format, print, and knit a `topic_table`
#'
#' Convert a [topic_table()] object to Typst, LaTeX or HTML source lines
#' (`format()`), a single source string (`as.character()`), print the source
#' (`print()`), or emit a fenced raw block for Quarto/knitr (`knit_print()`).
#'
#' @section LaTeX output:
#' As LaTeX, a table is a `longtable` whose topic values are merged, and
#' repeated with the continuation mark at the top of each page, by the LaTeX
#' package [topiclongtable](https://ctan.org/pkg/topiclongtable). topictable
#' includes that package, and a document knitted to LaTeX or PDF gets it by
#' itself; see [topic_table_latex_preamble()] for other documents, `.Rnw` files
#' among them. LaTeX has to
#' run several times, which Quarto, R Markdown and `latexmk` do when they
#' need to.
#'
#' The table differs from the one in Typst in these ways:
#'
#' * With `topic_layout = "auto"`, topic columns move to the heading line, the
#'   outermost first, one more at a time, while the table is wider than the line
#'   of text, until it fits or all of them have moved. LaTeX does so from the
#'   widths of its previous run. A document with several such tables of more
#'   than a page can take up to about ten runs. Quarto and R Markdown allow that
#'   many; `latexmk` stops at five unless `$max_repeat` is set higher.
#' * A table narrower than its heading lines is widened, up to the width of the
#'   line of text. A longer heading line wraps.
#' * A column without a value in `widths` is as wide as its longest cell, and
#'   its text does not wrap. Topic columns are such columns. Set `widths`, or
#'   `topic_layout = "auto"`, where a table is wider than the page. A fraction
#'   such as `"2fr"` needs a table in which every column has a width.
#' * The continuation mark is always shown, and its width counts for the
#'   column.
#' * A topic value in the middle or at the bottom is placed by the number of
#'   its rows, not by their height, so it is off where cells beside it wrap.
#' * `raw_cols` are LaTeX source rather than Typst markup.
#' * Dashed and dotted rules, font families, transparent colors, `gutter`,
#'   `header$inset`, `header$align$vertical`, every `inset` but `x`, group rules
#'   together with a grid, and a fill behind topic values that are not at the
#'   top of their cell are an error of class `"topictable_error_latex"`.
#' * The page wrapper ([topic_table_page_open()]) is for Typst only.
#'
#' @section HTML output:
#' As HTML, a table is a `<table>` whose topic values are merged cells, after a
#' `<style>` with the rules it needs, so that the lines can be put in any page.
#' A document knitted to HTML gets it by itself. On screen there are no pages: a
#' topic value stays at the top of the window while the rows of its group scroll
#' by, and the continuation mark is not shown.
#'
#' The table differs from the one in Typst in these ways:
#'
#' * Text wraps in every column, so a table is too wide only where its longest
#'   words do not fit. With `topic_layout = "auto"`, topic columns then move to
#'   the heading line, the outermost first, also when a window is made smaller.
#'   The width of the words is estimated from their letters, so a column can
#'   move a little before it has to, or, in a very wide font, a little late. A
#'   table that does not fit in any form scrolls sideways.
#' * A browser does not repeat a merged cell on the next page of a printed
#'   document, so there the rows of a group that goes on have no topic value.
#'   With `topic_keep_groups`, groups that fit on a page are kept together
#'   (`topic_keep_groups_min_fill` is not used). Use Typst or LaTeX for documents
#'   that are made for paper.
#' * Whether the column header repeats on printed pages is up to the browser.
#'   Heading lines do not repeat.
#' * Where some columns have a width that is a percentage or a fraction (such as
#'   `"2fr"`), those without one are as narrow as their words allow.
#' * `raw_cols` are HTML source.
#' * A page with a bar that stays at its top can cover the topic values. Set the
#'   CSS property `--topictable-offset` to the height of that bar, for example
#'   `:root { --topictable-offset: 4rem; }`.
#' * In Markdown documents, such as `github_document()`, a table is written
#'   without its `<style>`, because sites such as GitHub remove it. It then has
#'   the look of the site, and all topics are columns with `"auto"`.
#' * The page wrapper ([topic_table_page_open()]) is for Typst only.
#'
#' @param x A `topic_table` object.
#' @param ... For `as.character()` and `print()`, passed to `format()`;
#'   otherwise unused.
#' @param output The language of the source: `"typst"`, `"latex"` or `"html"`.
#'   `knit_print()` chooses it from the format of the document.
#' @returns
#' * `format()` returns a character vector of source lines.
#' * `as.character()` returns a single string of source lines joined with
#'   `"\n"`.
#' * `print()` writes the formatted lines with `cat()` and returns `x`
#'   invisibly.
#' * `knit_print()` returns a `knitr::asis_output()` object containing the
#'   fenced raw block: `{=latex}` where the document is knitted to LaTeX or
#'   PDF, `{=html}` where it is knitted to HTML or Markdown, and `{=typst}`
#'   where it is knitted to Typst or without Pandoc. Other formats, such as
#'   Word, are an error of class `"topictable_error_output"`. In a `.Rnw`
#'   document it is the LaTeX source without a fence.
#' @examples
#' tbl <- topic_table(data.frame(x = 1:2, y = c("a", "b")))
#' format(tbl)
#' as.character(tbl)
#' print(tbl)
#' print(tbl, output = "latex")
#' print(tbl, output = "html")
#' @export
format.topic_table <- function(x, ..., output = c("typst", "latex", "html")) {
  output <- .validate_output(output)
  if (output == "latex") {
    return(.latex_table(x))
  }
  if (output == "html") {
    return(.html_table(x))
  }
  parts <- .typst_table_parts(x)
  c(parts$defs, parts$call)
}

#' @rdname format.topic_table
#' @export
as.character.topic_table <- function(x, ...) {
  paste(format(x, ...), collapse = "\n")
}

#' @rdname format.topic_table
#' @export
print.topic_table <- function(x, ...) {
  cat(format(x, ...), sep = "\n")
  invisible(x)
}

#' @rdname format.topic_table
#' @exportS3Method knitr::knit_print
knit_print.topic_table <- function(x, ...) {
  output <- .knit_output(knitr::pandoc_to())
  lines <- if (output == "html") {
    # Markdown pages, such as those of GitHub, show a `<style>` as text.
    .html_table(x, css = !grepl("^(markdown|commonmark|gfm)", knitr::pandoc_to()))
  } else {
    format(x, output = output)
  }
  # A raw block is Pandoc's syntax, which a LaTeX (Rnw) document has not.
  if (output != "latex" || !is.null(knitr::pandoc_to())) {
    lines <- c(sprintf("```{=%s}", output), lines, "```")
  }
  knitr::asis_output(
    paste(lines, collapse = "\n"),
    meta = if (output == "latex") .latex_dependencies()
  )
}

# The language of a table in a document that is knitted.
#
# @param to The format Pandoc writes, or `NULL` outside of Pandoc.
# @returns `"typst"`, `"latex"` or `"html"`.
# @keywords internal
.knit_output <- function(to) {
  if (knitr::is_latex_output()) {
    "latex"
  } else if (is.null(to) || startsWith(to, "typst")) {
    "typst"
  } else if (knitr::is_html_output() || startsWith(to, "commonmark")) {
    "html"
  } else {
    topictable_abort(
      sprintf(
        "A `topic_table` cannot be shown in a document of format \"%s\": only Typst, LaTeX, PDF and HTML documents are supported.",
        to
      ),
      "output"
    )
  }
}

# Validate the `output` argument; the vector of both choices is the default.
.validate_output <- function(output) {
  choices <- c("typst", "latex", "html")
  if (identical(output, choices)) {
    return("typst")
  }
  .validate_choice(output, choices, "output", "output")
}

# The Typst source of a table, in two parts, and what a page wrapper needs to
# know of it (see `.typst_page_member()`).
#
# @param x A `topic_table` object.
# @returns A list of `defs`, the top-level definitions written before the
#   table (`#let` lines; none for a table without topic columns); `call`, the
#   source that writes the table (the `#table(` of a plain table, or the call
#   of a table with topic columns); and `member`, the facts a page wrapper
#   builds the table's member from: `n_topic`, the forms the table can take
#   (`first` and `last`), `auto`, `asked` (the layout asked for), `rows`,
#   `marked_lines`, `asks`, `caption`, the column names (`topic_cols`,
#   `data_cols`) and the words of each data column (`data_words`).
# @keywords internal
.typst_table_parts <- function(x) {
  stopifnot(inherits(x, "topic_table"))
  tt <- x
  x <- tt$x
  topic_cols <- tt$topic_cols
  caption <- tt$caption
  raw_cols <- tt$raw_cols
  opts <- tt$options
  topic_labels <- opts$topic$labels
  topic_layout <- .resolve_topic_layout_for_cols(opts$topic$layout, topic_cols)
  topic_continued <- if (is.null(opts$topic$continued)) "" else typst_escape(opts$topic$continued)
  topic_rules <- isTRUE(opts$topic$rule$show)
  topic_keep <- opts$topic$keep_groups
  widths <- tt$widths
  header_cols <- tt$header_cols
  data_align <- .typst_resolve_data_align(tt$align, header_cols, opts)
  n_topic <- length(topic_cols)
  # The form of the table: how many of its outermost topic columns are in
  # the heading line. The others are columns, before the data columns. With
  # "auto" the form is found where the table is written.
  auto <- n_topic > 0 && all(topic_layout == "auto")
  form <- sum(topic_layout == "header")
  data_cols <- setdiff(names(x), topic_cols)
  n_data <- length(data_cols)
  header_attrs <- .typst_header_cell_attrs(opts)
  heads <- .typst_wrap_cell(
    .typst_cell(.typst_style_markup(typst_escape(data_cols), opts$header$font, bold_shorthand = TRUE)),
    header_attrs
  )
  topic_heads <- .typst_cell(.typst_style_markup(typst_escape(topic_cols), opts$header$font, bold_shorthand = TRUE))
  n_row <- nrow(x)
  hc_font <- opts$header$column$font
  hc_fill <- if (is.null(opts$header$column$fill$color)) NULL else .typst_color(opts$header$column$fill$color)
  # Format each data column once and build per-row cell expressions.
  col_texts <- vector("list", n_data)
  for (j in seq_len(n_data)) {
    cn <- data_cols[[j]]
    col_texts[[j]] <- .typst_column_text(
      x[[cn]],
      raw = cn %in% raw_cols,
      na_text = opts$na_text,
      minus_sign = opts$minus_sign
    )
  }
  cells <- vector("list", n_row)
  for (i in seq_len(n_row)) {
    row_cells <- character(n_data)
    for (j in seq_len(n_data)) {
      txt <- col_texts[[j]][[i]]
      is_raw_cell <- (data_cols[[j]] %in% raw_cols) && startsWith(trimws(txt), "#table.cell")
      if (j <= header_cols && !is_raw_cell) {
        txt <- .typst_style_markup(txt, hc_font)
        cell_str <- .typst_cell(txt)
        if (!is.null(hc_fill)) {
          cell_str <- sprintf("table.cell(fill: %s, %s)", hc_fill, cell_str)
        }
        row_cells[[j]] <- cell_str
      } else {
        row_cells[[j]] <- .typst_cell(txt)
      }
    }
    cells[[i]] <- row_cells
  }

  # The words of each column that is not a topic column, and of the header of
  # every column: what a page wrapper checks a column's width against (see
  # `.typst_page_member()`). A raw column's cells are markup, which has no
  # words to cut out of the text, so only its header's words are checked.
  data_words <- character(n_data)
  for (j in seq_len(n_data)) {
    cn <- data_cols[[j]]
    if (cn %in% raw_cols) {
      data_words[[j]] <- "()"
    } else if (j <= header_cols) {
      data_words[[j]] <- .typst_styled_words(col_texts[[j]], hc_font)
    } else {
      data_words[[j]] <- .typst_topic_words(col_texts[[j]])
    }
  }
  scope <- .typst_table_scope_rules(opts)
  member <- list(
    n_topic = n_topic, first = form, last = form, auto = auto, asked = topic_layout, rows = n_row,
    marked_lines = FALSE, asks = FALSE, caption = caption, topic_cols = topic_cols, data_cols = data_cols,
    data_words = data_words, head_words = .typst_header_words(c(topic_cols, data_cols), opts$header$font),
    line_words = rep("()", n_topic),
    scope_rules = scope$rules, scoped_table = scope$scoped_table
  )
  if (n_topic == 0 || n_row == 0) {
    # No group to show: a table as Typst has it, with the topic columns that
    # are not in a heading line in its column header.
    lead <- seq_len(n_topic)[topic_layout != "header"]
    topic_col_align <- .typst_topic_col_align(opts)
    grid_arg <- .typst_grid_stroke_arg(opts)
    fill_arg <- .typst_table_fill_arg(opts$fill, plain = TRUE)
    vline_line <- if (header_cols > 0 && isTRUE(opts$header$column$rule$show)) {
      sprintf("  %s,", .typst_vline(length(lead) + header_cols, .typst_stroke(opts$header$column$rule, opts$rule)))
    }
    header_repeat <- if (isTRUE(opts$header$repeating)) "true" else "false"
    hlines <- .typst_frame_hlines(opts)
    bottom_hline <- if (!is.null(hlines$bottom)) sprintf("  %s,", hlines$bottom)
    lead_heads <- .typst_wrap_cell(topic_heads[lead], header_attrs)
    header_items <- c(hlines$top, lead_heads, heads, hlines$header)
    row_lines <- if (n_row > 0L) {
      sprintf("  %s,", vapply(cells, paste, character(1), collapse = ", "))
    } else {
      character(0)
    }
    plain_call <- c(
      "#table(",
      sprintf("  columns: %s,", resolve_typst_widths(x[data_cols], widths, n_lead = length(lead))),
      sprintf("  align: %s,", .typst_array(c(rep(topic_col_align, length(lead)), data_align))),
      if (!is.null(grid_arg)) paste0("  ", grid_arg),
      if (!is.null(fill_arg)) paste0("  ", fill_arg),
      vline_line,
      sprintf("  table.header(repeat: %s, %s,),", header_repeat, paste(header_items, collapse = ", ")),
      row_lines,
      bottom_hline,
      ")"
    )
    # Its columns as written: the topic columns not in a heading line, then
    # the data columns, each with its words.
    lead_words <- character(length(lead))
    for (k in seq_along(lead)) {
      cn <- topic_cols[[lead[[k]]]]
      lead_words[[k]] <- .typst_topic_words(.typst_column_text(x[[cn]], minus_sign = opts$minus_sign))
    }
    member$topic_cols <- character(0)
    member$data_cols <- c(topic_cols[lead], data_cols)
    member$data_words <- c(lead_words, data_words)
    member$head_words <- .typst_header_words(member$data_cols, opts$header$font)
    member$line_words <- character(0)
    member$n_topic <- 0L
    member$first <- 0L
    member$last <- 0L
    member$auto <- FALSE
    member$plain_call <- plain_call
    return(list(defs = character(0), call = .typst_wrap_scope(plain_call, scope$rules), member = member))
  }

  changes <- topic_group_changes(x, topic_cols)
  topic_text <- vector("list", n_topic)
  names(topic_text) <- topic_cols
  distinct <- vector("list", n_topic)
  for (lvl in seq_len(n_topic)) {
    cn <- topic_cols[[lvl]]
    topic_text[[lvl]] <- .typst_column_text(x[[cn]], minus_sign = opts$minus_sign)
    distinct[[lvl]] <- .typst_topic_distinct(topic_text[[lvl]], is.na(x[[cn]]))
  }
  # The forms the table can have, by which topic columns can be a column and
  # which can be in the heading line: the one its layout says, or with
  # "auto" every one from all of them as columns to all of them in the
  # line. A table has to keep a column, so one whose every column is a topic
  # column keeps the innermost.
  last <- if (auto) n_topic - (n_data == 0) else form
  can_column <- seq_len(n_topic) > if (auto) 0L else form
  can_line <- seq_len(n_topic) <= last
  heading_repeating <- isTRUE(opts$topic$heading$repeating)
  marked_lines <- last > 0 && heading_repeating && nzchar(topic_continued)
  # The values a topic column shown as a column can repeat with the mark.
  repeat_values <- vector("list", n_topic)
  for (lvl in seq_len(n_topic)) {
    if (!can_column[[lvl]] || !nzchar(topic_continued)) {
      repeat_values[[lvl]] <- character(0)
    } else {
      repeat_values[[lvl]] <- .typst_topic_repeat_values(topic_text[[lvl]], changes[, lvl])
    }
  }
  # A table asks for room for its marks (see `.typst_topic_call()`) when it
  # has a marked line or a value to mark, and when the width of each of its
  # columns is its content's or a length: a share of the table's width
  # ("40%", "2fr") is no width in the layout without bounds that the asking
  # is decided from.
  asks <- (marked_lines || any(lengths(repeat_values) > 0)) && !any(grepl("(%|fr)$", widths))

  tc_font <- opts$topic$column$font
  tc_omit_bold_false <- !isTRUE(opts$font$bold)
  tc_font_args <- .typst_text_args(tc_font, omit_bold_false = tc_omit_bold_false)
  tc_continued_expr <- if (length(tc_font_args) == 0L) {
    "topictable-topic-continued"
  } else {
    sprintf("text(%s, topictable-topic-continued)", paste(tc_font_args, collapse = ", "))
  }
  heading_style <- .typst_heading_style_wrap(opts$topic$heading$font)
  label_sep <- .typst_escape_inline(opts$topic$label_sep)
  missing_text <- typst_escape(opts$topic$missing_text)
  blank_text <- typst_escape(opts$topic$blank_text)

  # A topic column's words and its values as a cell shows them, where it
  # can be a column; its values as a heading line shows them, where it can
  # be in the line.
  words <- character(n_topic)
  repeats <- character(n_topic)
  values <- character(n_topic)
  pieces <- character(n_topic)
  line_words <- character(n_topic)
  for (lvl in seq_len(n_topic)) {
    words[[lvl]] <- if (can_column[[lvl]]) {
      .typst_styled_words(topic_text[[lvl]], tc_font, omit_bold_false = tc_omit_bold_false)
    } else {
      "()"
    }
    rep_vals <- if (asks) repeat_values[[lvl]] else character(0)
    repeats[[lvl]] <- .typst_content_array(.typst_style_markup(rep_vals, tc_font, omit_bold_false = tc_omit_bold_false))
    values[[lvl]] <- if (can_column[[lvl]]) {
      .typst_topic_cell_values(distinct[[lvl]]$text, tc_font, omit_bold_false = tc_omit_bold_false)
    } else {
      "()"
    }
    if (!can_line[[lvl]]) {
      pieces[[lvl]] <- "()"
      line_words[[lvl]] <- "()"
    } else {
      piece_texts <- .typst_topic_pieces(
        typst_escape(topic_cols[[lvl]]),
        distinct[[lvl]]$text,
        topic_labels,
        distinct[[lvl]]$missing,
        label_sep = label_sep,
        missing_text = missing_text,
        blank_text = blank_text
      )
      pieces[[lvl]] <- .typst_array(.typst_cell(piece_texts))
      line_words[[lvl]] <- .typst_styled_words(piece_texts, opts$topic$heading$font, bold_shorthand = TRUE)
    }
  }
  # The outermost topic column whose group each row starts, if any.
  start <- apply(changes, 1, function(starts) match(TRUE, starts, nomatch = n_topic + 1L))
  index <- matrix(vapply(distinct, function(column) column$index, integer(n_row)), nrow = n_row)
  # The data columns' widths, as Typst tracks: their own, or automatic.
  tracks <- resolve_typst_widths(x[data_cols], widths)
  if (is.null(widths)) {
    tracks <- sprintf("(auto,) * %s", tracks)
  }
  has_cell_fill <- !is.null(opts$fill$stripe) ||
    (header_cols > 0L && !is.null(opts$header$column$fill$color)) ||
    !is.null(opts$topic$column$fill$color)
  cell_fields <- c("body", "rowspan", "breakable", if (has_cell_fill) "fill")
  line_fields <- c("body", "colspan", "align", if (!is.null(opts$topic$heading$fill$color)) "fill")
  # What every table with topic columns has; the Typst functions of what
  # its forms have (topic columns shown as columns, heading lines with a
  # mark, a width to measure); its data and the function that builds it;
  # the functions that find its form, which build it to try one; and its
  # call.
  defs <- c(
    .typst_topic_shared_defs(topic_continued, topic_cols),
    if (any(can_column)) .typst_topic_column_defs(words, repeats, caption, continued_expr = tc_continued_expr),
    if (marked_lines) .typst_topic_line_defs(mark_expr = heading_style$mark_expr),
    if (asks || auto || any(can_column)) .typst_topic_width_defs(cell_fields = cell_fields, line_fields = line_fields),
    .typst_topic_data(topic_heads, values, pieces, start, index, vapply(cells, .typst_array, character(1))),
    .typst_topic_builder(n_topic, tracks, data_align, header_cols, heads, topic_rules = topic_rules, opts = opts),
    if (any(can_column)) .typst_topic_narrow_defs(),
    if (any(can_column) && topic_keep) .typst_topic_keep_defs(n_topic, n_data, opts = opts),
    if (auto) .typst_topic_auto_defs(n_topic, last)
  )
  call <- if (auto) {
    .typst_topic_auto_call(marked_lines, asks, n_row, caption, topic_keep = topic_keep)
  } else {
    .typst_topic_call(form, n_topic, marked_lines, asks, n_row, topic_layout, caption, topic_keep = topic_keep)
  }
  call <- .typst_wrap_scope(call, scope$rules)
  member$line_words <- line_words
  member$first <- if (auto) 0L else form
  member$last <- last
  member$marked_lines <- marked_lines
  member$asks <- asks
  member$topic_keep <- topic_keep
  list(defs = defs, call = call, member = member)
}

#' Typst show-set rules for Quarto table figures
#'
#' Returns the Typst rules for the figures Quarto writes a table in
#' (`kind: "quarto-float-tbl"`), configured by `figure$breakable`,
#' `figure$caption_sticky`, and `figure$caption_position`:
#'
#' * `breakable`: controls whether a long table may break across pages
#'   (`figure$breakable`, default `TRUE`; Typst's `figure` is non-breakable by
#'   default, verified against Typst 0.14.2 -- without `breakable: true`, a
#'   table taller than one page overlaps itself rather than continuing onto
#'   the next page).
#' * `caption_sticky`: controls whether the caption at
#'   `figure$caption_position` (default `"top"`) stays on the page of the
#'   table's first rows (`figure$caption_sticky`, default `TRUE`) rather than
#'   being left alone at the foot of a page. Both are show-set rules, so they
#'   can be written before every table without exceeding Typst's maximum show
#'   rule depth.
#'
#' Emit these rules in their own top-level `{=typst}` block *before* a
#' Quarto `::: {#tbl-<label>}` div, not inside it: a `#show` rule placed
#' inside the div ends up nested inside Quarto's `#figure(...)` call, too
#' late to affect that figure itself.
#'
#' @param options `NULL` (use the session default from
#'   `getOption("topictable.options")`, or package defaults), a
#'   [topictable_options()] object, or a plain named list of options.
#' @param ... Flattened option overrides routed like [topictable_options()]
#'   (for example `figure_breakable = FALSE`, `figure_caption_sticky = FALSE`,
#'   `figure_caption_position = "bottom"`), taking precedence over `options`.
#'   Only figure options apply here; others given in `...` are an error, and
#'   in `options` they are ignored.
#' @returns A named character vector of two Typst source lines, named
#'   `breakable` and `caption_sticky`.
#' @examples
#' typst_figure_rules()
#' typst_figure_rules(figure_caption_position = "bottom")
#' @export
typst_figure_rules <- function(options = NULL, ...) {
  .typst_figure_rules(options = options, ...)
}

# The Typst rules for the figures Quarto writes a table in
# (`kind: "quarto-float-tbl"`):
#
# * `breakable`: `figure$breakable` (default `TRUE`). Typst's `figure` is
#   non-breakable by default (verified against Typst 0.14.2 -- without this,
#   a table taller than one page overlaps itself rather than continuing onto
#   the next page).
# * `caption_sticky`: `figure$caption_sticky` (default `TRUE`) on captions at
#   `figure$caption_position` (default `"top"`). A caption is laid out as a
#   block, and a sticky block is moved to the next page with what follows it
#   rather than left alone at the foot of a page. Both are show-set rules, so
#   they can be written before every table: a show rule with a function,
#   repeated, nests, and some 40 tables exceed Typst's maximum show rule
#   depth.
#
# @param options `NULL`, a `"topictable_options"` object, or a plain named
#   list.
# @param ... Flattened option overrides applied on top of `options`.
# @returns A character vector of Typst source lines, named `breakable` and
#   `caption_sticky`.
# @keywords internal
.typst_figure_rules <- function(options = NULL, ...) {
  opts <- .resolve_call_options(options, list(...), disallowed = .options_except("figure"))
  breakable <- if (opts$figure$breakable) "true" else "false"
  sticky <- if (opts$figure$caption_sticky) "true" else "false"
  pos <- opts$figure$caption_position
  c(
    breakable = sprintf("#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: %s)", breakable),
    caption_sticky = sprintf(
      "#show figure.caption.where(kind: \"quarto-float-tbl\", position: %s): set block(sticky: %s)",
      pos, sticky
    )
  )
}
