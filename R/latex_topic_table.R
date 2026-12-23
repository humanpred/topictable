# Font changes for a `"topictable_options_font"` object, as LaTeX declarations.
#
# @param font_opt A `"topictable_options_font"` object.
# @param omit_bold_false Logical scalar; omit `\mdseries` when `TRUE`, because
#   the text around is regular already.
# @returns A single string, `""` when nothing is set.
# @keywords internal
.latex_font <- function(font_opt, omit_bold_false = FALSE) {
  size <- if (!is.null(font_opt$size)) {
    unit <- sub("^[0-9.]+", "", font_opt$size)
    leading <- .format_number(1.2 * as.numeric(sub("[a-z]+$", "", font_opt$size)))
    sprintf(
      "\\fontsize{%s}{%s}\\selectfont",
      .latex_length(font_opt$size),
      .latex_length(paste0(leading, unit))
    )
  }
  color <- if (!is.null(font_opt$color)) .latex_color(font_opt$color)
  bold <- if (!is.null(font_opt$bold)) {
    if (isTRUE(font_opt$bold)) "\\bfseries" else if (!omit_bold_false) "\\mdseries"
  }
  italic <- if (!is.null(font_opt$italic)) {
    if (isTRUE(font_opt$italic)) "\\itshape" else "\\upshape"
  }
  paste(c(size, color, bold, italic), collapse = "")
}

# Apply font declarations to LaTeX text. Empty strings are left empty.
# `\leavevmode` keeps a color change at the start of a paragraph cell from
# moving its first line.
#
# @param text Character vector of LaTeX.
# @param font Font declarations from `.latex_font()`.
# @returns Character vector of the same length as `text`.
# @keywords internal
.latex_style <- function(text, font) {
  if (!nzchar(font)) {
    return(text)
  }
  if (grepl("\\color", font, fixed = TRUE)) {
    font <- paste0("\\leavevmode", font)
  }
  ifelse(nzchar(text), sprintf("{%s %s}", font, text), text)
}

# A validated length in LaTeX's units: a point of the options is 1/72 inch, as
# in Typst, which is TeX's `bp`.
.latex_length <- function(x) {
  sub("pt$", "bp", x)
}

.latex_hex <- function(col) {
  toupper(substr(as.character(col), 2L, 7L))
}

.latex_color <- function(col) {
  sprintf("\\color[HTML]{%s}", .latex_hex(col))
}

.latex_cell_fill <- function(col) {
  if (is.null(col)) "" else sprintf("\\cellcolor[HTML]{%s}", .latex_hex(col))
}

# A rule's width and color, its own or those of the table's default rule.
#
# @param rule A `"topictable_options_rule"` object.
# @param default_rule The table-wide rule options (`opts$rule`).
# @returns A list of `width` (a LaTeX length or `NULL`) and `color` (a
#   `"topictable_color"` object or `NULL`).
# @keywords internal
.latex_rule_style <- function(rule, default_rule) {
  width <- if (is.null(rule$width)) default_rule$width else rule$width
  list(
    width = if (!is.null(width)) .latex_length(width),
    color = if (is.null(rule$color)) default_rule$color else rule$color
  )
}

# The rule itself, for a horizontal rule across `n_col` columns.
#
# @param style A list from `.latex_rule_style()`.
# @param n_col The number of columns.
# @param inner Whether the rules between rows have a style of their own. They
#   are drawn in `\arrayrulewidth` and its color, as `\hline` is.
# @returns A single LaTeX source line.
# @keywords internal
.latex_hline <- function(style, n_col, inner = FALSE) {
  if (is.null(style$width) && is.null(style$color) && !inner) {
    return("\\hline")
  }
  sprintf(
    "\\multispan{%s}{%s\\leaders\\hrule height %s\\hfill}\\cr",
    n_col,
    if (is.null(style$color)) "" else .latex_color(style$color),
    .latex_rule_width(style)
  )
}

.latex_rule_width <- function(style) {
  if (is.null(style$width)) "0.4pt" else style$width
}

.latex_vline <- function(style, inner = FALSE) {
  if (is.null(style$width) && is.null(style$color) && !inner) {
    return("|")
  }
  sprintf(
    "!{%s\\vrule width %s}",
    if (is.null(style$color)) "" else .latex_color(style$color),
    .latex_rule_width(style)
  )
}

# The widths of the data columns as LaTeX lengths. A Typst track holds the
# cell's inset, and a LaTeX paragraph column does not, so it is taken off.
#
# @param widths `NULL`, or validated `widths` in column order.
# @param n_data The number of data columns.
# @param n_topic The number of topic columns, which have the width of their
#   content.
# @param rules The widths of the table's vertical rules, which fractions of
#   the line width do not include.
# @returns A character vector, `NA` for a column as wide as its content.
# @keywords internal
.latex_widths <- function(widths, n_data, n_topic, rules = character(0)) {
  if (is.null(widths)) {
    return(rep(NA_character_, n_data))
  }
  auto <- widths == "auto"
  share <- grepl("fr$", widths)
  if (any(share) && (any(auto) || n_topic > 0L)) {
    topictable_abort(
      paste(
        "`widths` cannot give a column a fraction (\"fr\") in LaTeX output when another column, or a topic column,",
        "has an automatic width; use a length or a percentage."
      ),
      c("latex", "widths")
    )
  }
  out <- .latex_length(widths)
  percent <- grepl("%$", widths)
  out[percent] <- sprintf(
    "%s\\linewidth",
    vapply(as.numeric(sub("%$", "", widths[percent])) / 100, .format_number, character(1))
  )
  if (any(share)) {
    parts <- as.numeric(sub("fr$", "", widths[share]))
    if (sum(parts) == 0) {
      topictable_abort("`widths` cannot be all zero fractions in LaTeX output.", c("latex", "widths"))
    }
    rest <- paste0("\\dimexpr\\linewidth", paste(sprintf("-%s", c(out[!share], rules)), collapse = ""), "\\relax")
    out[share] <- sprintf("%s%s", vapply(parts / sum(parts), .format_number, character(1)), rest)
  }
  out <- sprintf("\\dimexpr %s-2\\tabcolsep\\relax", out)
  out[auto] <- NA_character_
  out
}

# LaTeX column types from horizontal alignment, width and vertical alignment.
# Vertical alignment matters only to a column whose text can wrap.
.latex_column_type <- function(align, width = NA_character_, vertical = NULL) {
  align <- if (is.null(align) || is.na(align) || align == "auto") "left" else align
  if (is.na(width)) {
    return(substr(align, 1L, 1L))
  }
  ragged <- switch(align, left = "\\raggedright", right = "\\raggedleft", center = "\\centering")
  type <- switch(if (is.null(vertical)) "top" else vertical, top = "p", middle = "m", bottom = "b")
  sprintf(">{%s\\arraybackslash}%s{%s}", ragged, type, width)
}

# Refuse the options a table has set that LaTeX output cannot follow, so that
# none is dropped without notice.
#
# @param opts A `"topictable_options"` object.
# @param layout The layout of each topic column.
# @param header_cols The number of row-header columns.
# @returns `invisible(NULL)`.
# @keywords internal
.check_latex_options <- function(opts, layout, header_cols) {
  headings <- any(layout != "column")
  fonts <- list(
    font = opts$font, `header$font` = opts$header$font,
    `header$column$font` = opts$header$column$font, `topic$column$font` = opts$topic$column$font,
    `topic$heading$font` = if (headings) opts$topic$heading$font
  )
  rules <- list(
    `frame$top` = opts$frame$top, `frame$bottom` = opts$frame$bottom, grid = opts$grid,
    `header$rule` = opts$header$rule, `header$column$rule` = if (header_cols > 0L) opts$header$column$rule, `topic$rule` = opts$topic$rule
  )
  insets <- list(inset = opts$inset[setdiff(names(opts$inset), "x")], `header$inset` = opts$header$inset)
  used <- opts
  if (!headings) {
    used$topic$heading <- NULL
  }
  colors <- .latex_option_colors(used)
  bad <- c(
    sprintf("%s$face", names(fonts)[!vapply(fonts, function(font) is.null(font$face), logical(1))]),
    sprintf("%s$style", names(rules)[vapply(rules, .latex_dashed, logical(1), default_rule = opts$rule)]),
    names(insets)[lengths(lapply(insets, unlist)) > 0L],
    if (length(unlist(opts$gutter)) > 0L) "gutter",
    if (!is.null(opts$header$align$vertical)) "header$align$vertical",
    if (isTRUE(opts$grid$show) && isTRUE(opts$topic$rule$show)) "topic$rule with grid",
    if (any(!endsWith(colors, "ff"))) "a color with transparency",
    if (.latex_hides_topics(opts, layout[layout != "header"])) "a fill behind topic values that are not at the top"
  )
  if (length(bad) > 0L) {
    topictable_abort(
      sprintf("LaTeX output does not support: %s.", paste(bad, collapse = ", ")),
      c("latex", "options")
    )
  }
  invisible(NULL)
}

# Whether any cell under the column header has a fill, which would cover the
# rule above it if the rule took no height.
.latex_fills_body <- function(opts, headings) {
  fills <- list(opts$fill, opts$header$column$fill, opts$topic$column$fill, if (headings) opts$topic$heading$fill)
  length(unlist(lapply(fills, .latex_option_colors))) > 0L
}

# Whether fills would cover topic values: LaTeX paints a merged cell row by row,
# so the fill of a row covers what the rows above it have written over it. A
# value at the top is in the group's first row, painted last there.
.latex_hides_topics <- function(opts, layout) {
  vertical <- .latex_topic_vertical(opts)
  filled <- !is.null(opts$fill$color) || !is.null(opts$topic$column$fill$color)
  length(layout) > 0L && filled && !identical(vertical, "top")
}

.latex_topic_vertical <- function(opts) {
  own <- opts$topic$column$align$vertical
  if (!is.null(own)) own else if (!is.null(opts$align$vertical)) opts$align$vertical else "top"
}

# Whether a rule that is shown is dashed or dotted.
.latex_dashed <- function(rule, default_rule) {
  style <- if (is.null(rule$style)) default_rule$style else rule$style
  isTRUE(rule$show) && !is.null(style) && !identical(style, "solid")
}

# Every color set in the options, as `#rrggbbaa`.
.latex_option_colors <- function(opts) {
  if (inherits(opts, "topictable_color")) {
    return(as.character(opts))
  }
  if (!is.list(opts)) {
    return(character(0))
  }
  unlist(lapply(unclass(opts), .latex_option_colors), use.names = FALSE)
}

# A column's cells as LaTeX: as `.typst_column_text()`, with LaTeX's escapes and
# minus sign.
.latex_column_text <- function(x, raw = FALSE, na_text = NULL, minus_sign = TRUE) {
  is_na <- is.na(x)
  text <- .column_display_text(x)
  if (!raw) {
    text <- latex_escape(text)
    if (is.numeric(x) && isTRUE(minus_sign)) {
      text <- gsub("-", "$-$", text, fixed = TRUE)
    }
  }
  if (!is.null(na_text)) {
    text[is_na] <- latex_escape(na_text)
  }
  text
}

# The topic columns' cells: `\Topic[value]` where a group starts and `\Topic`
# where it goes on. `\Topic` compares a value with the one above it, so where
# two groups in a row read the same (a missing and an empty value), the second
# one is told apart by a `\relax`, which shows nothing.
#
# @param x The table's data frame.
# @param topic_cols The topic columns, outer to inner.
# @param changes The matrix from `topic_group_changes()`.
# @param opts A `"topictable_options"` object.
# @returns A character matrix of the size of `changes`.
# @keywords internal
.latex_topic_cells <- function(x, topic_cols, changes, opts) {
  font <- .latex_font(opts$topic$column$font, omit_bold_false = !isTRUE(opts$font$bold))
  out <- matrix("\\Topic", nrow = nrow(changes), ncol = ncol(changes))
  for (lvl in seq_along(topic_cols)) {
    text <- .latex_style(.latex_column_text(x[[topic_cols[[lvl]]]], minus_sign = opts$minus_sign), font)
    starts <- which(changes[, lvl])
    value <- text[starts]
    marked <- FALSE
    for (k in seq_along(value)[-1L]) {
      marked <- !marked && identical(text[starts[[k]]], text[starts[[k - 1L]]])
      if (marked) {
        value[[k]] <- paste0(value[[k]], "\\relax")
      }
    }
    out[starts, lvl] <- sprintf("\\Topic[%s]", value)
  }
  out
}

# `\TopicGroupBreak{rows}{level}` before the first row of each group, one for
# each topic column whose group starts there, outer to inner: the rows of the
# group, and how many topic columns are inside it.
#
# @param changes The matrix from `topic_group_changes()`.
# @returns A character vector with one element per row, `""` where no group
#   starts.
# @keywords internal
.latex_group_breaks <- function(changes) {
  n_row <- nrow(changes)
  n_topic <- ncol(changes)
  out <- character(n_row)
  for (lvl in seq_len(n_topic)) {
    starts <- which(changes[, lvl])
    rows <- diff(c(starts, n_row + 1L))
    out[starts] <- paste0(out[starts], sprintf("\\TopicGroupBreak{%d}{%d}", as.integer(rows), n_topic - lvl))
  }
  out
}

# `\TopicHeading{level}{{value}...}` before each row that starts a group of a
# topic that is, or can be, in the heading line: the outermost of these topics
# that changes, and the values of all of them.
#
# @param x The table's data frame.
# @param topic_cols The topic columns, outer to inner.
# @param n_head How many of them are or can be in the heading line.
# @param changes The matrix from `topic_group_changes()`.
# @param opts A `"topictable_options"` object.
# @returns A character vector with one element per row, `""` where the heading
#   line goes on.
# @keywords internal
.latex_headings <- function(x, topic_cols, n_head, changes, opts) {
  out <- character(nrow(x))
  if (n_head == 0L) {
    return(out)
  }
  # A group of an inner topic starts wherever one of an outer topic does.
  starts <- which(changes[, n_head])
  level <- max.col(changes[starts, seq_len(n_head), drop = FALSE], ties.method = "first")
  values <- character(length(starts))
  for (lvl in seq_len(n_head)) {
    topic <- x[[topic_cols[[lvl]]]][starts]
    piece <- .typst_topic_pieces(
      latex_escape(topic_cols[[lvl]]),
      .latex_column_text(topic, minus_sign = opts$minus_sign),
      opts$topic$labels,
      is.na(topic),
      label_sep = latex_escape(opts$topic$label_sep),
      missing_text = latex_escape(opts$topic$missing_text),
      blank_text = latex_escape(opts$topic$blank_text)
    )
    values <- sprintf("%s{%s}", values, piece)
  }
  out[starts] <- sprintf("\\TopicHeading{%d}{%s}", level, values)
  out
}

# The settings of the topiclongtable package. Every table writes all of them,
# so that a setting of the document does not change it.
#
# @param opts A `"topictable_options"` object.
# @param headings The number of topic columns in the heading line, or `"auto"`.
# @returns A single string.
# @keywords internal
.latex_setup <- function(opts, headings) {
  heading <- opts$topic$heading
  align <- heading$align$horizontal
  used <- !identical(headings, 0L)
  heading_fill <- if (is.null(heading$fill$color)) opts$fill$color else heading$fill$color
  continued <- if (!is.null(opts$topic$continued)) {
    .latex_style(
      latex_escape(opts$topic$continued),
      .latex_font(opts$topic$column$font, omit_bold_false = !isTRUE(opts$font$bold))
    )
  }
  heading_keys <- if (used) {
    sprintf(
      ",heading-style={%s},heading-separator={%s},heading-align=%s,heading-fill={%s},heading-continued={%s},heading-repeat=%s,heading-vertical-rules=%s",
      .latex_font(heading$font),
      latex_escape(heading$sep),
      if (is.null(align) || align == "auto") "left" else align,
      if (is.null(heading_fill)) "" else sprintf("[HTML]{%s}", .latex_hex(heading_fill)),
      if (is.null(opts$topic$continued)) "" else latex_escape(opts$topic$continued),
      if (isTRUE(heading$repeating)) "true" else "false",
      if (isTRUE(opts$grid$show)) "true" else "false"
    )
  }
  sprintf(
    "\\TopicSetup{continued={%s},vertical=%s,width=natural,rules=%s,rule-space=%s,keep-groups=%s,keep-groups-min-fill=%s,headings=%s%s}",
    if (is.null(continued)) "" else continued,
    .latex_topic_vertical(opts),
    if (isTRUE(opts$grid$show)) "all" else if (isTRUE(opts$topic$rule$show)) "topic" else "none",
    if (.latex_fills_body(opts, used)) "true" else "false",
    if (opts$topic$keep_groups) "true" else "false",
    .format_number(opts$topic$keep_groups_min_fill),
    headings,
    if (is.null(heading_keys)) "" else heading_keys
  )
}

# The LaTeX source of a table: a `longtable` inside `topiclongtable*`. Quarto
# gives a table its caption and number where it finds `\begin{longtable}`.
#
# @param tt A `topic_table` object.
# @returns A character vector of LaTeX source lines.
# @keywords internal
.latex_table <- function(tt) {
  x <- tt$x
  opts <- tt$options
  topic_cols <- tt$topic_cols
  layout <- .resolve_topic_layout_for_cols(opts$topic$layout, topic_cols)
  .check_latex_options(opts, layout, tt$header_cols)
  # LaTeX draws a rule without a color in the color of the text.
  if (is.null(opts$rule$color) && !is.null(opts$font$color)) {
    opts$rule$color <- topictable_color("black")
  }
  data_cols <- setdiff(names(x), topic_cols)
  n_data <- length(data_cols)
  # The outermost topics that are in the heading line, or with "auto" those that
  # LaTeX can put there. A table has to keep a column, so one whose every
  # column is a topic column keeps the innermost.
  auto <- nrow(x) > 0L && any(layout == "auto") && length(topic_cols) > (n_data == 0L)
  n_head <- if (auto) length(topic_cols) - (n_data == 0L) else sum(layout == "header")
  shown_topics <- if (auto) topic_cols else topic_cols[seq_along(topic_cols) > n_head]
  # The columns LaTeX leaves out where their topic is in the heading line.
  optional <- seq_len(if (auto) n_head else 0L)
  n_topic <- length(shown_topics)
  n_col <- n_topic + n_data
  n_row <- nrow(x)
  header_cols <- tt$header_cols
  grid <- isTRUE(opts$grid$show)
  inner <- if (grid) opts$grid else if (isTRUE(opts$topic$rule$show)) opts$topic$rule
  inner_style <- .latex_rule_style(inner, opts$rule)
  styled <- !is.null(inner) && length(unlist(inner_style)) > 0L

  # The vertical rule before the first column and after each column.
  bars <- rep(if (grid) .latex_vline(inner_style) else "", n_col + 1L)
  bar_widths <- rep(if (grid) .latex_rule_width(inner_style) else NA_character_, n_col + 1L)
  if (header_cols > 0L && isTRUE(opts$header$column$rule$show)) {
    header_style <- .latex_rule_style(opts$header$column$rule, opts$rule)
    bars[[n_topic + header_cols + 1L]] <- .latex_vline(header_style, inner = styled)
    bar_widths[[n_topic + header_cols + 1L]] <- .latex_rule_width(header_style)
  }

  widths <- c(rep(NA_character_, n_topic), .latex_widths(tt$widths, n_data, n_topic, bar_widths[!is.na(bar_widths)]))
  topic_h <- opts$topic$column$align$horizontal
  aligns <- c(rep(if (is.null(topic_h)) "left" else topic_h, n_topic), tt$align)
  is_header_col <- seq_len(n_col) %in% (n_topic + seq_len(header_cols))
  types <- character(n_col)
  head_types <- character(n_col)
  for (j in seq_len(n_col)) {
    vertical <- opts$align$vertical
    if (is_header_col[[j]] && !is.null(opts$header$column$align$vertical)) {
      vertical <- opts$header$column$align$vertical
    }
    types[[j]] <- .latex_column_type(aligns[[j]], widths[[j]], vertical)
    head_types[[j]] <- if (is.null(opts$header$align$horizontal)) {
      types[[j]]
    } else {
      .latex_column_type(opts$header$align$horizontal, widths[[j]], vertical)
    }
  }
  heads <- .latex_style(latex_escape(c(shown_topics, data_cols)), .latex_font(opts$header$font))
  head_fill <- if (is.null(opts$header$fill$color)) opts$fill$color else opts$header$fill$color
  heads <- paste0(.latex_cell_fill(head_fill), heads)
  own_type <- head_types != types
  before <- c(bars[[1L]], rep("", n_col - 1L))
  # The rule at the left belongs to whichever of these cells is the first left.
  if (auto && nzchar(bars[[1L]])) {
    before[optional + 1L] <- sprintf("*{\\numexpr1-\\TopicColumn{%d}\\relax}{%s}", optional, bars[[1L]])
  }
  heads[own_type] <- sprintf(
    "\\multicolumn{1}{%s%s%s}{%s}", before, head_types, bars[-1L], heads
  )[own_type]

  n_span <- if (auto) {
    sprintf("\\numexpr%d%s\\relax", n_col - n_head, paste(sprintf("+\\TopicColumn{%d}", optional), collapse = ""))
  } else {
    as.character(n_col)
  }
  frame <- list(top = opts$frame$top, header = opts$header$rule, bottom = opts$frame$bottom)
  hlines <- lapply(frame, function(rule) {
    if (isTRUE(rule$show)) {
      .latex_hline(.latex_rule_style(rule, opts$rule), n_span, inner = styled)
    } else if (grid) {
      .latex_hline(inner_style, n_span)
    }
  })
  head_row <- paste(.latex_join_cells(matrix(heads, nrow = 1L), optional, "\\TopicHeaderCells"), "\\\\")
  specs <- paste0(c(if (auto) "T" else "F", rep("T", n_col - 1L)), types, bars[-1L])
  specs[optional] <- sprintf("*{\\TopicColumn{%d}}{%s}", optional, specs[optional])
  c(
    "\\begingroup",
    if (!is.null(opts$inset$x)) sprintf("\\setlength{\\tabcolsep}{%s}", .latex_length(opts$inset$x)),
    if (styled && !is.null(inner_style$width)) sprintf("\\setlength{\\arrayrulewidth}{%s}", inner_style$width),
    if (nzchar(.latex_font(opts$font))) .latex_font(opts$font),
    .latex_setup(opts, headings = if (auto) "auto" else n_head),
    "\\begin{topiclongtable*}",
    if (styled && !is.null(inner_style$color)) sprintf("\\arrayrulecolor[HTML]{%s}", .latex_hex(inner_style$color)),
    sprintf("\\begin{longtable}{%s%s}", bars[[1L]], paste(specs, collapse = "")),
    hlines$top,
    head_row,
    hlines$header,
    if (isTRUE(opts$header$repeating)) "\\endhead" else c("\\endfirsthead", "\\endhead"),
    if (grid) c(.latex_hline(inner_style, n_span), "\\endfoot"),
    if (!is.null(hlines$bottom)) c(hlines$bottom, "\\endlastfoot"),
    .latex_rows(tt, data_cols, topic_cols, shown_topics, n_head, optional),
    "\\end{longtable}",
    "\\end{topiclongtable*}",
    "\\endgroup"
  )
}

# Join the cells of each row. The first ones are arguments of a command of
# topiclongtable where LaTeX can leave them out; it writes their separators.
#
# @param cells A character matrix of cells.
# @param optional The columns LaTeX can leave out: none, or the first ones.
# @param command The command that takes them.
# @returns A character vector with one element per row.
# @keywords internal
.latex_join_cells <- function(cells, optional, command) {
  kept <- apply(cells[, setdiff(seq_len(ncol(cells)), optional), drop = FALSE], 1L, paste, collapse = " & ")
  if (length(optional) == 0L) {
    return(kept)
  }
  braced <- cells[, optional, drop = FALSE]
  braced[] <- sprintf("{%s}", braced)
  sprintf("%s{%s} %s", command, apply(braced, 1L, paste, collapse = ""), kept)
}

# The body rows of a table.
#
# @param tt A `topic_table` object.
# @param data_cols,topic_cols The names of its data and topic columns.
# @param shown_topics The topic columns that are, or can be, columns.
# @param n_head How many topic columns are, or can be, in the heading line.
# @param optional The columns LaTeX can leave out.
# @returns A character vector of LaTeX source lines, one per row.
# @keywords internal
.latex_rows <- function(tt, data_cols, topic_cols, shown_topics, n_head, optional) {
  x <- tt$x
  opts <- tt$options
  n_row <- nrow(x)
  if (n_row == 0L) {
    return(character(0))
  }
  # As in Typst, a stripe is for the data cells: a topic value can span both.
  topic_fill <- .latex_cell_fill(opts$fill$color)
  row_fill <- rep(topic_fill, n_row)
  if (!is.null(opts$fill$stripe)) {
    row_fill[seq_len(n_row) %% 2L == 0L] <- .latex_cell_fill(opts$fill$stripe)
  }
  header_font <- .latex_font(opts$header$column$font)
  cells <- matrix("", nrow = n_row, ncol = length(data_cols))
  for (j in seq_along(data_cols)) {
    raw <- data_cols[[j]] %in% tt$raw_cols
    text <- .latex_column_text(x[[data_cols[[j]]]], raw = raw, na_text = opts$na_text, minus_sign = opts$minus_sign)
    fill <- row_fill
    if (j <= tt$header_cols) {
      text <- .latex_style(text, header_font)
      if (!is.null(opts$header$column$fill$color)) {
        fill <- .latex_cell_fill(opts$header$column$fill$color)
      }
    }
    cells[, j] <- paste0(fill, text)
  }
  start <- ""
  if (length(topic_cols) > 0L) {
    changes <- topic_group_changes(x, topic_cols)
    topics <- .latex_topic_cells(x, topic_cols, changes, opts)
    if (!is.null(opts$topic$column$fill$color)) {
      topic_fill <- .latex_cell_fill(opts$topic$column$fill$color)
    }
    topics[] <- paste0(topic_fill, topics)
    cells <- cbind(topics[, topic_cols %in% shown_topics, drop = FALSE], cells)
    start <- paste0(.latex_headings(x, topic_cols, n_head, changes, opts), .latex_group_breaks(changes))
  }
  if (length(topic_cols) > 0L || isTRUE(opts$grid$show)) {
    start <- paste0(start, "\\TopicLine ")
  }
  # In a table without `\TopicLine`, the empty argument keeps a cell that starts
  # with `[` or `*` from being read as an argument of the line end before it.
  end <- if (all(nzchar(start))) " \\\\" else " \\\\[0pt]"
  paste0(start, .latex_join_cells(cells, optional, "\\TopicCells"), end)
}
