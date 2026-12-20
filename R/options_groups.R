# Coerce a logical scalar shorthand to `list(show = ...)`.
.shorthand_rule <- function(val, full_name) {
  if (!is.object(val) && is.logical(val) && length(val) == 1L && !is.na(val)) {
    return(list(show = unname(val)))
  }
  NULL
}

# Coerce a color string or `"topictable_color"` shorthand to `list(color = ...)`.
.shorthand_fill <- function(val, full_name) {
  if (inherits(val, "topictable_color") ||
      (!is.object(val) && is.character(val) && length(val) == 1L && !is.na(val))) {
    return(list(color = val))
  }
  NULL
}

# Coerce a horizontal alignment string shorthand to `list(horizontal = ...)`.
.shorthand_align <- function(val, full_name) {
  if (!is.object(val) && is.character(val) && length(val) == 1L && !is.na(val)) {
    return(list(horizontal = unname(val)))
  }
  NULL
}

# Coerce an unnamed scalar length to `list(all = ...)` or a named length vector
# to a named list of inset sides.
.shorthand_inset <- function(val, full_name) {
  if (!is.object(val) && (is.numeric(val) || is.character(val))) {
    if (is.null(names(val)) && length(val) == 1L) {
      return(list(all = unname(val)))
    }
    if (!is.null(names(val)) && length(val) >= 1L) {
      lst <- as.list(val)
      .validate_option_names(lst, full_name)
      return(lst)
    }
  }
  NULL
}

# Single specification table for all 14 option groups (6 reusable leaf groups,
# 7 section groups, and the root). Each entry declares its S3 class, exported
# constructor and coercer names, leaf validator keys, standalone defaults,
# optional scalar or vector shorthand coercion, and child subgroups with
# slot-level default overrides and disallowed keys.
.option_group_specs <- list(
  rule = list(
    class = "topictable_options_rule",
    constructor = "topictable_options_rule",
    coercer = "as_topictable_options_rule",
    leaves = c(
      show = "opt_flag",
      width = "pos_length",
      color = "color",
      style = "rule_style"
    ),
    defaults = list(
      show = NULL,
      width = NULL,
      color = NULL,
      style = NULL
    ),
    shorthand = list(
      coerce = .shorthand_rule,
      expected = "a single TRUE/FALSE"
    ),
    subgroups = list()
  ),
  font = list(
    class = "topictable_options_font",
    constructor = "topictable_options_font",
    coercer = "as_topictable_options_font",
    leaves = c(
      face = "font_face",
      size = "pos_length",
      color = "color",
      bold = "opt_flag",
      italic = "opt_flag"
    ),
    defaults = list(
      face = NULL,
      size = NULL,
      color = NULL,
      bold = NULL,
      italic = NULL
    ),
    subgroups = list()
  ),
  fill = list(
    class = "topictable_options_fill",
    constructor = "topictable_options_fill",
    coercer = "as_topictable_options_fill",
    leaves = c(
      color = "color",
      stripe = "color"
    ),
    defaults = list(
      color = NULL,
      stripe = NULL
    ),
    shorthand = list(
      coerce = .shorthand_fill,
      expected = "a single color"
    ),
    subgroups = list()
  ),
  align = list(
    class = "topictable_options_align",
    constructor = "topictable_options_align",
    coercer = "as_topictable_options_align",
    leaves = c(
      numeric = "halign",
      other = "halign",
      horizontal = "halign",
      vertical = "valign"
    ),
    defaults = list(
      numeric = NULL,
      other = NULL,
      horizontal = NULL,
      vertical = NULL
    ),
    shorthand = list(
      coerce = .shorthand_align,
      expected = "a single alignment string"
    ),
    subgroups = list()
  ),
  inset = list(
    class = "topictable_options_inset",
    constructor = "topictable_options_inset",
    coercer = "as_topictable_options_inset",
    leaves = c(
      all = "nonneg_length",
      x = "nonneg_length",
      y = "nonneg_length",
      top = "nonneg_length",
      bottom = "nonneg_length",
      left = "nonneg_length",
      right = "nonneg_length"
    ),
    defaults = list(
      all = NULL,
      x = NULL,
      y = NULL,
      top = NULL,
      bottom = NULL,
      left = NULL,
      right = NULL
    ),
    shorthand = list(
      coerce = .shorthand_inset,
      expected = "a single length, or a named length vector"
    ),
    subgroups = list()
  ),
  gutter = list(
    class = "topictable_options_gutter",
    constructor = "topictable_options_gutter",
    coercer = "as_topictable_options_gutter",
    leaves = c(
      column = "nonneg_length",
      row = "nonneg_length"
    ),
    defaults = list(
      column = NULL,
      row = NULL
    ),
    subgroups = list()
  ),
  frame = list(
    class = "topictable_options_frame",
    constructor = "topictable_options_frame",
    coercer = "as_topictable_options_frame",
    leaves = character(0),
    defaults = list(),
    subgroups = list(
      top = list(group = "rule", defaults = list(show = TRUE), disallowed = character(0)),
      bottom = list(group = "rule", defaults = list(show = TRUE), disallowed = character(0))
    )
  ),
  column = list(
    class = "topictable_options_column",
    constructor = "topictable_options_column",
    coercer = "as_topictable_options_column",
    leaves = character(0),
    defaults = list(),
    subgroups = list(
      rule = list(group = "rule", defaults = list(), disallowed = character(0)),
      font = list(group = "font", defaults = list(), disallowed = character(0)),
      fill = list(group = "fill", defaults = list(), disallowed = "stripe"),
      align = list(group = "align", defaults = list(), disallowed = c("numeric", "other"))
    )
  ),
  header = list(
    class = "topictable_options_header",
    constructor = "topictable_options_header",
    coercer = "as_topictable_options_header",
    leaves = c(
      repeating = "flag"
    ),
    defaults = list(
      repeating = TRUE
    ),
    subgroups = list(
      font = list(group = "font", defaults = list(bold = TRUE), disallowed = character(0)),
      fill = list(group = "fill", defaults = list(), disallowed = "stripe"),
      align = list(group = "align", defaults = list(), disallowed = c("numeric", "other")),
      inset = list(group = "inset", defaults = list(), disallowed = character(0)),
      rule = list(group = "rule", defaults = list(show = TRUE), disallowed = character(0)),
      column = list(group = "column", defaults = list(rule = list(show = TRUE)), disallowed = character(0))
    )
  ),
  heading = list(
    class = "topictable_options_heading",
    constructor = "topictable_options_heading",
    coercer = "as_topictable_options_heading",
    leaves = c(
      repeating = "flag",
      sep = "text"
    ),
    defaults = list(
      repeating = TRUE,
      sep = ", "
    ),
    subgroups = list(
      font = list(group = "font", defaults = list(bold = TRUE), disallowed = character(0)),
      fill = list(group = "fill", defaults = list(), disallowed = "stripe"),
      align = list(group = "align", defaults = list(horizontal = "left"), disallowed = c("numeric", "other", "vertical"))
    )
  ),
  topic = list(
    class = "topictable_options_topic",
    constructor = "topictable_options_topic",
    coercer = "as_topictable_options_topic",
    leaves = c(
      layout = "topic_layout",
      labels = "flag",
      label_sep = "text",
      continued = "opt_text_trimmed",
      missing_text = "text",
      blank_text = "text",
      keep_groups = "flag",
      keep_groups_min_fill = "unit_interval"
    ),
    defaults = list(
      layout = "column",
      labels = FALSE,
      label_sep = ": ",
      continued = "(continued)",
      missing_text = "(missing)",
      blank_text = "(blank)",
      keep_groups = TRUE,
      keep_groups_min_fill = 0.5
    ),
    subgroups = list(
      rule = list(group = "rule", defaults = list(show = FALSE), disallowed = character(0)),
      column = list(
        group = "column",
        defaults = list(font = list(bold = FALSE), align = list(horizontal = "left")),
        disallowed = "rule"
      ),
      heading = list(group = "heading", defaults = list(), disallowed = character(0))
    )
  ),
  page = list(
    class = "topictable_options_page",
    constructor = "topictable_options_page",
    coercer = "as_topictable_options_page",
    leaves = c(
      orientation = "page_orientation",
      limit = "pos_number"
    ),
    defaults = list(
      orientation = "auto",
      limit = NULL
    ),
    subgroups = list()
  ),
  figure = list(
    class = "topictable_options_figure",
    constructor = "topictable_options_figure",
    coercer = "as_topictable_options_figure",
    leaves = c(
      breakable = "flag",
      caption_sticky = "flag",
      caption_position = "caption_position"
    ),
    defaults = list(
      breakable = TRUE,
      caption_sticky = TRUE,
      caption_position = "top"
    ),
    subgroups = list()
  ),
  root = list(
    class = "topictable_options",
    constructor = "topictable_options",
    coercer = "as_topictable_options",
    leaves = c(
      na_text = "opt_text",
      minus_sign = "flag"
    ),
    defaults = list(
      na_text = NULL,
      minus_sign = TRUE
    ),
    subgroups = list(
      rule = list(group = "rule", defaults = list(style = "solid"), disallowed = "show"),
      frame = list(group = "frame", defaults = list(), disallowed = character(0)),
      grid = list(group = "rule", defaults = list(show = FALSE), disallowed = character(0)),
      font = list(group = "font", defaults = list(), disallowed = character(0)),
      fill = list(group = "fill", defaults = list(), disallowed = character(0)),
      align = list(group = "align", defaults = list(numeric = "right", other = "left"), disallowed = "horizontal"),
      inset = list(group = "inset", defaults = list(), disallowed = character(0)),
      gutter = list(group = "gutter", defaults = list(), disallowed = character(0)),
      header = list(group = "header", defaults = list(), disallowed = character(0)),
      topic = list(group = "topic", defaults = list(), disallowed = character(0)),
      page = list(group = "page", defaults = list(), disallowed = character(0)),
      figure = list(group = "figure", defaults = list(), disallowed = character(0))
    )
  )
)

#' Rule styling options
#'
#' Creates a validated `"topictable_options_rule"` object describing a table
#' rule (horizontal line, vertical line, or cell grid stroke). Standalone calls
#' default every option to `NULL` (unset / inherit) so the object can be reused
#' across slots (`frame`, `header`, `topic`, `grid`, and table-wide `rule`)
#' without overwriting slot-specific defaults.
#'
#' When mounted in a rule slot where `show` is allowed, a single logical value
#' (for example `topic_rule = TRUE` or `frame_top = FALSE`) may be passed as a
#' shorthand for `topictable_options_rule(show = ...)`.
#'
#' @param show Whether to draw the rule: `NULL` or `NA` (default: `NULL`,
#'   unset / inherit), `TRUE`, or `FALSE`.
#' @param width Rule thickness: `NULL` or `NA` (default: `NULL`), a single
#'   positive finite number interpreted in `pt` (for example `0.5` becomes
#'   `"0.5pt"`), or a positive length string with unit `pt`, `mm`, `cm`, `in`,
#'   or `em`.
#' @param color Rule color: `NULL` or `NA` (default: `NULL`), a color string
#'   accepted by [topictable_color()], or a `"topictable_color"` object.
#' @param style Line dash style: `NULL` or `NA` (default: `NULL`), `"solid"`,
#'   `"dashed"`, or `"dotted"`.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_rule"` object or named list
#'   whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`). Explicit non-`NULL` values for disallowed names
#'   raise a `topictable_error_disallowed` error; values inherited through
#'   `.base` are ignored.
#' @returns An object of class `c("topictable_options_rule",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_rule(width = 0.5, color = "grey60")
#' topictable_options_rule(show = TRUE, style = "dashed")
#' @export
topictable_options_rule <- function(..., show = NULL, width = NULL,
                                    color = NULL, style = NULL, .base = NULL,
                                    .disallowed = character(0)) {
  .options_group_entry("rule", match.call(), environment(), list(...), .base, .disallowed)
}

#' Font styling options
#'
#' Creates a validated `"topictable_options_font"` object describing text
#' typography for a table or table section. Standalone calls default every
#' option to `NULL` (unset / inherit) so a font theme can be reused across
#' table-wide, header, column, and heading slots without overwriting slot
#' defaults such as bold column headers.
#'
#' @param face Font family name(s): `NULL` or `NA` (default: `NULL`), or a
#'   non-empty character vector of non-blank font family names (fallback order).
#' @param size Font size: `NULL` or `NA` (default: `NULL`), a single positive
#'   finite number interpreted in `pt` (for example `9.5` becomes `"9.5pt"`),
#'   or a positive length string with unit `pt`, `mm`, `cm`, `in`, or `em`.
#' @param color Text color: `NULL` or `NA` (default: `NULL`), a color string
#'   accepted by [topictable_color()], or a `"topictable_color"` object.
#' @param bold Bold weight: `NULL` or `NA` (default: `NULL`), `TRUE`, or
#'   `FALSE`.
#' @param italic Italic style: `NULL` or `NA` (default: `NULL`), `TRUE`, or
#'   `FALSE`.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_font"` object or named list
#'   whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_font",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_font(face = "Arial", size = 9)
#' topictable_options_font(bold = TRUE, color = "#1f2937")
#' @export
topictable_options_font <- function(..., face = NULL, size = NULL,
                                    color = NULL, bold = NULL, italic = NULL,
                                    .base = NULL, .disallowed = character(0)) {
  .options_group_entry("font", match.call(), environment(), list(...), .base, .disallowed)
}

#' Fill styling options
#'
#' Creates a validated `"topictable_options_fill"` object describing background
#' fill and alternating row striping. Standalone calls default every option to
#' `NULL` (unset / inherit). When mounted in a section where `stripe` is
#' disallowed (such as `header`, `header$column`, `topic$column`, or
#' `topic$heading`), a pre-built `"topictable_options_fill"` object can still
#' be reused directly and its `stripe` value is ignored, while explicitly
#' setting `stripe` raises an error.
#'
#' When mounted in a fill slot, a single color string or `"topictable_color"`
#' object (for example `header_fill = "grey95"`) may be passed as a shorthand
#' for `topictable_options_fill(color = ...)`.
#'
#' @param color Background fill color: `NULL` or `NA` (default: `NULL`), a
#'   color string accepted by [topictable_color()], or a `"topictable_color"`
#'   object.
#' @param stripe Alternating body-row fill color: `NULL` or `NA` (default:
#'   `NULL`), a color string accepted by [topictable_color()], or a
#'   `"topictable_color"` object. Allowed only on table-wide `fill`. In a topic
#'   table, striping fills only data cells; a topic column's spanning cell
#'   covers rows from both stripes and stays unfilled unless
#'   `topic$column$fill` (`topic_column_fill`) is set.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_fill"` object or named list
#'   whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_fill",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_fill(color = "white", stripe = "grey95")
#' topictable_options_fill(color = topictable_color("steelblue", alpha = 0.1))
#' @export
topictable_options_fill <- function(..., color = NULL, stripe = NULL,
                                    .base = NULL, .disallowed = character(0)) {
  .options_group_entry("fill", match.call(), environment(), list(...), .base, .disallowed)
}

#' Alignment options
#'
#' Creates a validated `"topictable_options_align"` object describing
#' horizontal and vertical cell alignment. Standalone calls default every
#' option to `NULL` (unset / inherit).
#'
#' When mounted in an alignment slot where `horizontal` is allowed (such as
#' `header`, `header$column`, `topic$column`, or `topic$heading`), a single
#' alignment string (for example `header_align = "center"`) may be passed as a
#' shorthand for `topictable_options_align(horizontal = ...)`.
#'
#' @param numeric Default horizontal alignment for numeric data columns:
#'   `NULL` or `NA` (default: `NULL`), `"left"`, `"center"`, or `"right"`.
#' @param other Default horizontal alignment for non-numeric data columns:
#'   `NULL` or `NA` (default: `NULL`), `"left"`, `"center"`, or `"right"`.
#' @param horizontal Horizontal alignment for a specific table section:
#'   `NULL` or `NA` (default: `NULL`), `"left"`, `"center"`, or `"right"`.
#' @param vertical Vertical alignment: `NULL` or `NA` (default: `NULL`),
#'   `"top"`, `"middle"`, or `"bottom"`.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_align"` object or named list
#'   whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_align",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_align(numeric = "right", other = "left")
#' topictable_options_align(horizontal = "center", vertical = "middle")
#' @export
topictable_options_align <- function(..., numeric = NULL, other = NULL,
                                     horizontal = NULL, vertical = NULL,
                                     .base = NULL, .disallowed = character(0)) {
  .options_group_entry("align", match.call(), environment(), list(...), .base, .disallowed)
}

#' Cell inset (padding) options
#'
#' Creates a validated `"topictable_options_inset"` object describing cell
#' padding on all sides, horizontally/vertically, or per edge. Standalone calls
#' default every option to `NULL` (unset / inherit).
#'
#' When mounted in an inset slot (`inset` or `header$inset`), a single unnamed
#' length (for example `inset = 4` or `inset = "4pt"`) coerces to `all`, and a
#' named vector (for example `inset = c(x = 6, y = 3)`) coerces to the matching
#' inset sides.
#'
#' @param all Uniform padding on all sides: `NULL` or `NA` (default: `NULL`),
#'   a single non-negative finite number in `pt`, or a non-negative length
#'   string with unit `pt`, `mm`, `cm`, `in`, or `em`.
#' @param x Horizontal padding (`left` and `right`): `NULL` or `NA` (default:
#'   `NULL`), or a non-negative length.
#' @param y Vertical padding (`top` and `bottom`): `NULL` or `NA` (default:
#'   `NULL`), or a non-negative length.
#' @param top Top padding: `NULL` or `NA` (default: `NULL`), or a non-negative
#'   length.
#' @param bottom Bottom padding: `NULL` or `NA` (default: `NULL`), or a
#'   non-negative length.
#' @param left Left padding: `NULL` or `NA` (default: `NULL`), or a
#'   non-negative length.
#' @param right Right padding: `NULL` or `NA` (default: `NULL`), or a
#'   non-negative length.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_inset"` object or named list
#'   whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_inset",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_inset(all = 4)
#' topictable_options_inset(x = 6, y = "3pt")
#' @export
topictable_options_inset <- function(..., all = NULL, x = NULL, y = NULL,
                                     top = NULL, bottom = NULL, left = NULL,
                                     right = NULL, .base = NULL,
                                     .disallowed = character(0)) {
  .options_group_entry("inset", match.call(), environment(), list(...), .base, .disallowed)
}

#' Cell gutter options
#'
#' Creates a validated `"topictable_options_gutter"` object describing spacing
#' between table columns and rows. Standalone calls default both options to
#' `NULL` (unset / inherit).
#'
#' @param column Spacing between columns: `NULL` or `NA` (default: `NULL`), a
#'   single non-negative finite number in `pt`, or a non-negative length string
#'   with unit `pt`, `mm`, `cm`, `in`, or `em`.
#' @param row Spacing between rows: `NULL` or `NA` (default: `NULL`), a single
#'   non-negative finite number in `pt`, or a non-negative length string with
#'   unit `pt`, `mm`, `cm`, `in`, or `em`.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_gutter"` object or named
#'   list whose settings are inherited before applying explicit arguments.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_gutter",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_gutter(column = 4, row = 2)
#' @export
topictable_options_gutter <- function(..., column = NULL, row = NULL,
                                      .base = NULL, .disallowed = character(0)) {
  .options_group_entry("gutter", match.call(), environment(), list(...), .base, .disallowed)
}

#' Table frame rule options
#'
#' Creates a validated `"topictable_options_frame"` object controlling the top
#' and bottom horizontal rules framing a table.
#'
#' @param top Top rule options: a [topictable_options_rule()] object, a named
#'   list, a logical shorthand for `show`, or `NULL` for slot defaults
#'   (`show = TRUE`, other fields `NULL`).
#' @param bottom Bottom rule options: a [topictable_options_rule()] object, a
#'   named list, a logical shorthand for `show`, or `NULL` for slot defaults
#'   (`show = TRUE`, other fields `NULL`).
#' @param ... Flattened child options such as `top_width`, `top_color`,
#'   `bottom_show`, or `bottom_style`.
#' @param .base Optional base `"topictable_options_frame"` object or named list.
#' @param .disallowed Character vector of subgroup names disallowed in this
#'   group (default: `character(0)`).
#' @returns An object of class `c("topictable_options_frame",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_frame()
#' topictable_options_frame(top_width = 1.2, bottom = FALSE)
#' @export
topictable_options_frame <- function(..., top = NULL, bottom = NULL,
                                     .base = NULL, .disallowed = character(0)) {
  .options_group_entry("frame", match.call(), environment(), list(...), .base, .disallowed)
}

#' Special column styling options
#'
#' Creates a validated `"topictable_options_column"` object describing styling
#' for row-header columns (`header$column`, for `header_cols`) or topic columns
#' (`topic$column`). In `fill`, `stripe` is disallowed; in `align`, `numeric`
#' and `other` are disallowed.
#'
#' @param rule Vertical separator rule options: a [topictable_options_rule()]
#'   object, a named list, a logical shorthand for `show`, or `NULL` for slot
#'   defaults (all `NULL` standalone; `show = TRUE` inside `header$column`;
#'   disallowed inside `topic$column`).
#' @param font Font options: a [topictable_options_font()] object, a named
#'   list, or `NULL` for slot defaults (all `NULL` standalone; `bold = FALSE`
#'   inside `topic$column`).
#' @param fill Fill options (`stripe` disallowed): a
#'   [topictable_options_fill()] object, a named list, a color shorthand, or
#'   `NULL` for slot defaults (all `NULL`).
#' @param align Alignment options (`numeric` and `other` disallowed): a
#'   [topictable_options_align()] object, a named list, a horizontal alignment
#'   shorthand, or `NULL` for slot defaults (all `NULL` standalone;
#'   `horizontal = "left"` inside `topic$column`).
#' @param ... Flattened child options such as `rule_width`, `font_bold`,
#'   `fill_color`, or `align_vertical`.
#' @param .base Optional base `"topictable_options_column"` object or named
#'   list.
#' @param .disallowed Character vector of subgroup names disallowed in this
#'   group (default: `character(0)`).
#' @returns An object of class `c("topictable_options_column",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_column(font_bold = TRUE, rule_width = 1)
#' @export
topictable_options_column <- function(..., rule = NULL, font = NULL,
                                      fill = NULL, align = NULL, .base = NULL,
                                      .disallowed = character(0)) {
  .options_group_entry("column", match.call(), environment(), list(...), .base, .disallowed)
}

#' Column header options
#'
#' Creates a validated `"topictable_options_header"` object controlling the
#' table's column header row and leading row-header columns (`header_cols`).
#'
#' @param repeating Whether the column header repeats at the top of each page
#'   (default: `TRUE`).
#' @param font Header font options: a [topictable_options_font()] object, a
#'   named list, or `NULL` for slot defaults (`bold = TRUE`, other fields
#'   `NULL`).
#' @param fill Header fill options (`stripe` disallowed): a
#'   [topictable_options_fill()] object, a named list, a color shorthand, or
#'   `NULL` for slot defaults (`color = NULL`).
#' @param align Header alignment options (`numeric` and `other` disallowed): a
#'   [topictable_options_align()] object, a named list, a horizontal alignment
#'   shorthand, or `NULL` for slot defaults (all `NULL`).
#' @param inset Header cell padding options: a [topictable_options_inset()]
#'   object, a named list, a length/vector shorthand, or `NULL` for slot
#'   defaults (all `NULL`).
#' @param rule Horizontal rule below the column header: a
#'   [topictable_options_rule()] object, a named list, a logical shorthand for
#'   `show`, or `NULL` for slot defaults (`show = TRUE`, other fields `NULL`).
#' @param column Row-header column styling (`header_cols`): a
#'   [topictable_options_column()] object, a named list, or `NULL` for slot
#'   defaults (`rule$show = TRUE`, other fields `NULL`).
#' @param ... Flattened child options such as `font_face`, `fill_color`,
#'   `rule_width`, or `column_rule_width`.
#' @param .base Optional base `"topictable_options_header"` object or named
#'   list.
#' @param .disallowed Character vector of option or subgroup names disallowed
#'   in this group (default: `character(0)`).
#' @returns An object of class `c("topictable_options_header",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_header()
#' topictable_options_header(fill = "grey95", column_rule_width = 1)
#' @export
topictable_options_header <- function(..., repeating = TRUE, font = NULL,
                                      fill = NULL, align = NULL, inset = NULL,
                                      rule = NULL, column = NULL,
                                      .base = NULL, .disallowed = character(0)) {
  .options_group_entry("header", match.call(), environment(), list(...), .base, .disallowed)
}

#' Topic heading-line options
#'
#' Creates a validated `"topictable_options_heading"` object controlling topic
#' values displayed as full-width heading lines (`topic$layout = "header"` or
#' mixed layouts).
#'
#' @param repeating Whether the active topic heading line repeats at the top of
#'   continuation pages (default: `TRUE`).
#' @param sep Non-blank separator joining multiple topic columns in a heading
#'   line (default: `", "`).
#' @param font Heading-line font options: a [topictable_options_font()] object,
#'   a named list, or `NULL` for slot defaults (`bold = TRUE`, other fields
#'   `NULL`).
#' @param fill Heading-line fill options (`stripe` disallowed): a
#'   [topictable_options_fill()] object, a named list, a color shorthand, or
#'   `NULL` for slot defaults (`color = NULL`).
#' @param align Heading-line alignment options (`numeric`, `other`, and
#'   `vertical` disallowed): a [topictable_options_align()] object, a named
#'   list, a horizontal alignment shorthand, or `NULL` for slot defaults
#'   (`horizontal = "left"`).
#' @param ... Flattened child options such as `font_italic`, `fill_color`, or
#'   `align_horizontal`.
#' @param .base Optional base `"topictable_options_heading"` object or named
#'   list.
#' @param .disallowed Character vector of option or subgroup names disallowed
#'   in this group (default: `character(0)`).
#' @returns An object of class `c("topictable_options_heading",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_heading()
#' topictable_options_heading(sep = " | ", fill = "grey95")
#' @export
topictable_options_heading <- function(..., repeating = TRUE, sep = ", ",
                                       font = NULL, fill = NULL, align = NULL,
                                       .base = NULL,
                                       .disallowed = character(0)) {
  .options_group_entry("heading", match.call(), environment(), list(...), .base, .disallowed)
}

#' Topic column and group options
#'
#' Creates a validated `"topictable_options_topic"` object controlling topic
#' layout, continuation marks, group-keeping across page breaks, topic group
#' rules, topic column styling, and topic heading-line styling.
#'
#' @param layout Where each topic column is shown: `"column"` (default),
#'   `"header"`, `"auto"`, or a character vector of `"header"` and `"column"`
#'   values (unnamed with `"header"` before `"column"`, or named by topic
#'   column).
#' @param labels Whether heading-line values include their column names
#'   (default: `FALSE`).
#' @param label_sep Non-blank separator between column name and value when
#'   `labels = TRUE` (default: `": "`).
#' @param continued Continuation mark appended to repeated topic values on
#'   later pages: a single non-blank string (default: `"(continued)"`), or
#'   `NULL` / `NA` for no mark.
#' @param missing_text Non-blank display text for missing (`NA` / `NaN`) topic
#'   values in heading lines (default: `"(missing)"`).
#' @param blank_text Non-blank display text for blank topic values in heading
#'   lines (default: `"(blank)"`).
#' @param keep_groups Whether to keep topic groups together on a page when
#'   feasible (default: `TRUE`).
#' @param keep_groups_min_fill Minimum fraction `f` of usable page height (in
#'   `[0, 1]`, default: `0.5`) already filled before an outer topic group
#'   triggers an early break to stay together. At outer distance `d >= 1`
#'   above the innermost spanning topic level, the required filled fraction is
#'   `1 - (1 - f)^d` (so `f = 0` keeps every fitting outer group together,
#'   `f = 1` keeps only innermost groups together, and `f = 0.5` requires
#'   `0.5`, `0.75`, ... at successive outer levels).
#' @param rule Horizontal group divider rule options: a
#'   [topictable_options_rule()] object, a named list, a logical shorthand for
#'   `show`, or `NULL` for slot defaults (`show = FALSE`, other fields `NULL`;
#'   when shown, `width` inherits table-wide `rule$width` if set, else
#'   `"0.5pt"`).
#' @param column Styling for topic columns shown as columns (`rule`
#'   disallowed): a [topictable_options_column()] object, a named list, or
#'   `NULL` for slot defaults (`font$bold = FALSE`, `align$horizontal = "left"`).
#' @param heading Styling for topic heading lines: a
#'   [topictable_options_heading()] object, a named list, or `NULL` for slot
#'   defaults (`repeating = TRUE`, `sep = ", "`, `font$bold = TRUE`,
#'   `align$horizontal = "left"`).
#' @param ... Flattened child options such as `rule_show`, `rule_width`,
#'   `column_font_italic`, or `heading_fill_color`.
#' @param .base Optional base `"topictable_options_topic"` object or named
#'   list.
#' @param .disallowed Character vector of option or subgroup names disallowed
#'   in this group (default: `character(0)`).
#' @returns An object of class `c("topictable_options_topic",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_topic()
#' topictable_options_topic(layout = "auto", rule = TRUE, continued = NULL)
#' @export
topictable_options_topic <- function(..., layout = "column", labels = FALSE,
                                     label_sep = ": ",
                                     continued = "(continued)",
                                     missing_text = "(missing)",
                                     blank_text = "(blank)",
                                     keep_groups = TRUE,
                                     keep_groups_min_fill = 0.5,
                                     rule = NULL, column = NULL,
                                     heading = NULL, .base = NULL,
                                     .disallowed = character(0)) {
  .options_group_entry("topic", match.call(), environment(), list(...), .base, .disallowed)
}

#' Page wrapper options
#'
#' Creates a validated `"topictable_options_page"` object controlling page
#' orientation and column-width ratio limits used by the page wrapper.
#'
#' @param orientation Requested page orientation: `"auto"` (default),
#'   `"portrait"`, or `"landscape"`.
#' @param limit Optional positive finite numeric threshold for automatic
#'   orientation selection, or `NULL` / `NA` (default: `NULL`) for automatic
#'   behavior.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_page"` object or named list.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_page",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_page()
#' topictable_options_page(orientation = "landscape")
#' @export
topictable_options_page <- function(..., orientation = "auto", limit = NULL,
                                    .base = NULL, .disallowed = character(0)) {
  .options_group_entry("page", match.call(), environment(), list(...), .base, .disallowed)
}

#' Quarto table figure options
#'
#' Creates a validated `"topictable_options_figure"` object controlling the
#' Typst figure rules emitted for Quarto table floats.
#'
#' @param breakable Whether table figures are allowed to break across pages
#'   (default: `TRUE`).
#' @param caption_sticky Whether table captions stay attached to the first rows
#'   of the table across page breaks (default: `TRUE`).
#' @param caption_position Caption placement selector: `"top"` (default) or
#'   `"bottom"`.
#' @param ... Additional named options; unknown names raise a
#'   `topictable_error_options` error.
#' @param .base Optional base `"topictable_options_figure"` object or named
#'   list.
#' @param .disallowed Character vector of option names disallowed in this group
#'   (default: `character(0)`).
#' @returns An object of class `c("topictable_options_figure",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options_figure()
#' topictable_options_figure(caption_position = "bottom")
#' @export
topictable_options_figure <- function(..., breakable = TRUE,
                                      caption_sticky = TRUE,
                                      caption_position = "top",
                                      .base = NULL,
                                      .disallowed = character(0)) {
  .options_group_entry("figure", match.call(), environment(), list(...), .base, .disallowed)
}

#' Coerce a list or object to a `topictable` option group
#'
#' S3 generics converting `NULL` (group defaults), an existing object of the
#' target option-group class (re-validated), or a plain named list (nested,
#' flattened, or mixed) into the corresponding `"topictable_options_group"`
#' object.
#'
#' Coercion builds and validates every field of the target group without
#' applying top-level `.disallowed` exclusions (exclusions belong to the slot
#' where a group is mounted, not to the group itself). Plain-list `.base`
#' arguments passed to option constructors are coerced through the matching
#' `as_topictable_options_*()` generic first, so invalid values always error
#' before any mount-level exclusions drop disallowed fields.
#'
#' @param x `NULL`, an existing option-group object of the matching class, or a
#'   plain named list of options (nested, flattened, or mixed).
#' @param ... Additional arguments passed to S3 methods (currently unused).
#' @returns A validated option-group object of the matching class inheriting
#'   from `"topictable_options_group"`.
#' @seealso [as_topictable_options()] for the root options tree.
#' @examples
#' as_topictable_options_font(list(face = "Arial", size = 9))
#' as_topictable_options_fill(list(color = "white", stripe = "grey95"))
#' as_topictable_options_rule(NULL)
#'
#' f <- topictable_options_font(face = "Arial", size = 9)
#' identical(as_topictable_options_font(as.list(f)), f)
#' @rdname as_topictable_options_group
#' @export
as_topictable_options_rule <- function(x, ...) UseMethod("as_topictable_options_rule")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_font <- function(x, ...) UseMethod("as_topictable_options_font")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_fill <- function(x, ...) UseMethod("as_topictable_options_fill")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_align <- function(x, ...) UseMethod("as_topictable_options_align")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_inset <- function(x, ...) UseMethod("as_topictable_options_inset")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_gutter <- function(x, ...) UseMethod("as_topictable_options_gutter")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_frame <- function(x, ...) UseMethod("as_topictable_options_frame")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_column <- function(x, ...) UseMethod("as_topictable_options_column")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_header <- function(x, ...) UseMethod("as_topictable_options_header")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_heading <- function(x, ...) UseMethod("as_topictable_options_heading")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_topic <- function(x, ...) UseMethod("as_topictable_options_topic")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_page <- function(x, ...) UseMethod("as_topictable_options_page")

#' @rdname as_topictable_options_group
#' @export
as_topictable_options_figure <- function(x, ...) UseMethod("as_topictable_options_figure")
