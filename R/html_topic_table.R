# CSS declarations as the value of a `style` attribute.
#
# @param ... Character vectors or `NULL`, named by CSS property; `NULL` leaves
#   the property out.
# @returns A single string: `prop: value; prop: value`, or `""`.
# @keywords internal
.css <- function(...) {
  values <- c(...)
  paste(sprintf("%s: %s", names(values), values), collapse = "; ")
}

# HTML attributes from their values, without those that are empty.
#
# @param ... Character vectors of attribute values, named by attribute. They
#   are recycled against each other.
# @returns A character vector of attributes, each with a space before it.
# @keywords internal
.html_attrs <- function(...) {
  values <- list(...)
  out <- ""
  for (name in names(values)) {
    value <- as.character(values[[name]])
    out <- paste0(out, ifelse(nzchar(value), sprintf(" %s=\"%s\"", name, html_escape(value)), ""))
  }
  out
}

.html_color <- function(col) {
  if (is.null(col)) NULL else sub("ff$", "", as.character(col))
}

# Font changes for a `"topictable_options_font"` object, as named CSS values.
.html_font <- function(font) {
  c(
    if (!is.null(font$face)) c("font-family" = paste(.html_font_family(font$face), collapse = ", ")),
    if (!is.null(font$size)) c("font-size" = font$size),
    if (!is.null(font$color)) c(color = .html_color(font$color)),
    if (!is.null(font$bold)) c("font-weight" = if (isTRUE(font$bold)) "bold" else "normal"),
    if (!is.null(font$italic)) c("font-style" = if (isTRUE(font$italic)) "italic" else "normal")
  )
}

# Font families as CSS strings, except the generic families, which are keywords.
.html_font_family <- function(face) {
  generic <- face %in% c(
    "serif", "sans-serif", "monospace", "cursive", "fantasy", "system-ui",
    "ui-serif", "ui-sans-serif", "ui-monospace", "ui-rounded", "math", "emoji"
  )
  face[!generic] <- sprintf("'%s'", gsub("(['\\\\])", "\\\\\\1", face[!generic]))
  face
}

# A rule as a CSS border, with the table's default rule for what it leaves out.
#
# @param rule A `"topictable_options_rule"` object.
# @param default_rule The table-wide rule options (`opts$rule`).
# @param width The width where neither gives one.
# @returns A single string, or `NULL` for a rule that is not shown.
# @keywords internal
.html_rule <- function(rule, default_rule, width = "1px") {
  if (!isTRUE(rule$show)) {
    return(NULL)
  }
  own <- lapply(c("width", "style", "color"), function(key) {
    if (is.null(rule[[key]])) default_rule[[key]] else rule[[key]]
  })
  sprintf(
    "%s %s %s",
    if (is.null(own[[1L]])) width else own[[1L]],
    if (is.null(own[[2L]])) "solid" else own[[2L]],
    if (is.null(own[[3L]])) "currentcolor" else .html_color(own[[3L]])
  )
}

# The padding of a cell at each side, from the most specific option that is set.
#
# @param inset A `"topictable_options_inset"` object.
# @param default The padding of the sides it leaves out: `top`, `right`,
#   `bottom` and `left`.
# @returns A named character vector of four CSS lengths.
# @keywords internal
.html_inset <- function(inset, default = c(top = "0.2em", right = "0.5em", bottom = "0.2em", left = "0.5em")) {
  for (side in names(default)) {
    axis <- if (side %in% c("left", "right")) "x" else "y"
    set <- c(inset[[side]], inset[[axis]], inset$all)
    if (length(set) > 0L) {
      default[[side]] <- set[[1L]]
    }
  }
  default
}

.html_padding <- function(inset) {
  if (length(unlist(unclass(inset))) == 0L) NULL else paste(.html_inset(inset), collapse = " ")
}

.html_align_class <- function(align) {
  align[is.na(align) | align %in% c("auto", "left")] <- ""
  ifelse(nzchar(align), paste0("topictable-", align), "")
}

.html_column_text <- function(x, raw = FALSE, na_text = NULL, minus_sign = TRUE) {
  .escaped_column_text(x, html_escape, "&minus;", raw = raw, na_text = na_text, minus_sign = minus_sign)
}

# Join class names, leaving out empty ones.
.html_classes <- function(...) {
  trimws(gsub(" +", " ", paste(...)))
}

# `<col>` elements with the widths of the data columns. A browser takes a
# column's width as a wish, so a length is also the least width of the cells in
# the column header.
#
# @param widths `NULL`, or validated `widths` in column order.
# @returns A list of `col`, the width of each column, `least`, the least width
#   of its header cell, and `table`, the width of the table. `""` stands for one
#   that is not set.
# @keywords internal
.html_widths <- function(widths, n_data) {
  col <- if (is.null(widths)) rep("auto", n_data) else widths
  share <- grepl("fr$", col)
  parts <- as.numeric(sub("fr$", "", col[share]))
  if (any(share) && sum(parts) > 0) {
    taken <- sum(as.numeric(sub("%$", "", col[grepl("%$", col)])))
    col[share] <- sprintf("%s%%", vapply(max(0, 100 - taken) * parts / sum(parts), .format_number, character(1)))
  } else {
    col[share] <- "auto"
  }
  relative <- grepl("%$", col)
  list(
    col = ifelse(col == "auto", "", col),
    least = ifelse(col == "auto" | relative, "", col),
    table = if (any(relative)) "100%" else ""
  )
}

# An estimate of the width of the longest part of each text that a browser does
# not break, in units of the font size. The shares are those of common text
# fonts, rounded up.
#
# @param text A character vector of text, not of HTML.
# @param mono Whether the font gives every letter the same width.
# @returns A numeric vector of the length of `text`.
# @keywords internal
.html_text_width <- function(text, mono = FALSE) {
  # A line can end after a hyphen between letters, and between characters of
  # East Asian scripts.
  wide <- "[\\p{Han}\\p{Hiragana}\\p{Katakana}\\p{Hangul}]"
  ends <- sprintf("(?<=[[:alpha:]]-)(?=[[:alpha:]])|(?<=%s)(?=%s)", wide, wide)
  pieces <- strsplit(gsub(ends, " ", enc2utf8(text), perl = TRUE), "[ \t\r\n\f\v]+")
  chars <- strsplit(as.character(unlist(pieces)), "")
  classes <- list(
    c("[[:upper:]]", 0.7), c("[[:digit:]]", 0.56), c("[MWmw@%]", 0.9), c("[Iijltf.,:;'|!() -]", 0.36)
  )
  one <- unlist(chars)
  size <- rep(if (mono) 0.62 else 0.56, length(one))
  for (class in if (!mono) classes) {
    size[grepl(class[[1L]], one)] <- as.numeric(class[[2L]])
  }
  size[nchar(one, type = "width", allowNA = TRUE) %in% 2L] <- if (mono) 1.24 else 1
  piece <- factor(rep(seq_along(chars), lengths(chars)), levels = seq_along(chars))
  piece_width <- vapply(split(size, piece), sum, numeric(1))
  owner <- factor(rep(seq_along(pieces), lengths(pieces)), levels = seq_along(pieces))
  unname(vapply(split(piece_width, owner), max, numeric(1), 0))
}

# A length as a number of font sizes and a number of points.
.html_length <- function(x) {
  value <- as.numeric(sub("[a-z%]+$", "", x))
  unit <- sub("^[0-9.]+", "", x)
  points <- c(pt = 1, mm = 72 / 25.4, cm = 72 / 2.54, "in" = 72)
  if (unit == "em") c(value, 0) else if (unit %in% names(points)) c(0, value * points[[unit]]) else c(0, 0)
}

# One number for a length in font sizes and points, to compare it with others: a
# point is taken as a twelfth of the font size.
.html_size <- function(x) {
  x[[1L]] + x[[2L]] / 12
}

# The least width of a cell with any of some texts, as from `.html_length()`.
#
# @param text A character vector of text, not of HTML.
# @param font The `"topictable_options_font"` object of the cell, or `NULL`.
# @param inset The padding of the cell, from `.html_inset()`.
# @param opts A `"topictable_options"` object.
# @returns A numeric vector of two.
# @keywords internal
.html_cell_width <- function(text, font, inset, opts) {
  face <- if (is.null(font$face)) opts$font$face else font$face
  bold <- if (is.null(font$bold)) opts$font$bold else font$bold
  size <- if (is.null(font$size)) c(1, 0) else .html_length(font$size)
  mono <- length(face) > 0L && grepl("mono|courier|consol", face[[1L]], ignore.case = TRUE)
  width <- max(.html_text_width(unique(text), mono = mono), 0) * if (isTRUE(bold)) 1.1 else 1
  width * size + .html_length(inset[["left"]]) + .html_length(inset[["right"]])
}

# The least width of each column.
#
# @param tt A `topic_table` object.
# @param cols The names of the columns.
# @param least The width each of them is given, `""` for none.
# @returns A matrix with one row per column, as from `.html_length()`.
# @keywords internal
.html_column_widths <- function(tt, cols, least) {
  opts <- tt$options
  inset <- .html_inset(opts$inset)
  header_cols <- setdiff(names(tt$x), tt$topic_cols)[seq_len(tt$header_cols)]
  out <- matrix(0, nrow = length(cols), ncol = 2L)
  for (j in seq_along(cols)) {
    col <- cols[[j]]
    text <- .column_display_text(tt$x[[col]])
    if (col %in% tt$raw_cols) {
      text <- gsub("&#?[[:alnum:]]+;", "x", gsub("<[^>]*>", "", text))
    } else if (!is.null(opts$na_text) && !(col %in% tt$topic_cols)) {
      text <- c(text, opts$na_text)
    }
    font <- if (col %in% tt$topic_cols) opts$topic$column$font else if (col %in% header_cols) opts$header$column$font
    widths <- list(
      .html_cell_width(text, font, inset, opts),
      .html_cell_width(col, opts$header$font, .html_inset(opts$header$inset, inset), opts),
      if (nzchar(least[[j]])) .html_length(least[[j]]) + .html_length(inset[["left"]]) + .html_length(inset[["right"]]) else c(0, 0)
    )
    out[j, ] <- widths[[which.max(vapply(widths, .html_size, numeric(1)))]]
  }
  out
}

# The least width of a table in each of its forms.
#
# @param tt A `topic_table` object.
# @param shown The topic columns that are, or can be, columns.
# @param n_head How many topic columns are, or can be, in the heading line.
# @param auto Whether the space chooses how many are there.
# @param least The width each data column is given, `""` for none.
# @returns A matrix with one row per form, by how many topics are in the heading
#   line, as from `.html_length()`.
# @keywords internal
.html_form_widths <- function(tt, shown, n_head, auto, least) {
  opts <- tt$options
  data_cols <- setdiff(names(tt$x), tt$topic_cols)
  columns <- .html_column_widths(tt, c(tt$topic_cols[shown], data_cols), c(rep("", length(shown)), least))
  gutter <- if (is.null(opts$gutter$column)) c(0, 0) else .html_length(opts$gutter$column)
  forms <- if (auto) 0:n_head else n_head
  out <- matrix(0, nrow = length(forms), ncol = 2L)
  for (i in seq_along(forms)) {
    left <- columns[seq_len(nrow(columns)) >= i, , drop = FALSE]
    out[i, ] <- colSums(left) + (nrow(left) + 1) * gutter
    if (forms[[i]] > 0L && nrow(tt$x) > 0L) {
      text <- .html_heading_text(tt$x, tt$topic_cols[seq_len(forms[[i]])], opts, identity, "\u2212")
      line <- .html_cell_width(text, opts$topic$heading$font, .html_inset(opts$inset), opts)
      if (.html_size(line) > .html_size(out[i, ])) {
        out[i, ] <- line
      }
    }
  }
  out
}

# The CSS that puts topics in the heading line as the space gets narrower, and
# gives a table that does not fit in any form a scroll bar of its own. A table
# that fits has none, because topic values could not stay in view inside of it.
#
# The class names hold the widths, so that two tables with the same names have
# the same rules, and no rule depends on which table comes first.
#
# @param widths The matrix from `.html_form_widths()`.
# @returns A list of `class`, `css`, and `least`, the least width of the table as
#   a CSS length.
# @keywords internal
.html_space_css <- function(widths) {
  needs <- ceiling(widths * 10) / 10
  # A form is of use only to a space that is too narrow for all forms before it.
  for (i in seq_len(nrow(needs))[-1L]) {
    if (.html_size(needs[i, ]) > .html_size(needs[i - 1L, ])) {
      needs[i, ] <- needs[i - 1L, ]
    }
  }
  em <- vapply(needs[, 1L], .format_number, character(1))
  pt <- vapply(needs[, 2L], .format_number, character(1))
  lengths <- ifelse(needs[, 2L] == 0, sprintf("%sem", em), sprintf("calc(%sem + %spt)", em, pt))
  class <- paste0("topictable-below-", paste(gsub(".", "_", paste(em, pt, sep = "-"), fixed = TRUE), collapse = "-"))
  n_head <- nrow(needs) - 1L
  css <- character(0)
  for (form in seq_len(n_head)) {
    rows <- sprintf(".%s > table > tbody > tr", class)
    css <- c(
      css,
      sprintf(
        "@container (%swidth < %s) {",
        if (form < n_head) sprintf("%s <= ", lengths[[form + 1L]]) else "",
        lengths[[form]]
      ),
      sprintf("  .%s .topictable-topic-%d { display: none; }", class, seq_len(form)),
      # Bootstrap has an `!important` rule for `hidden` elements.
      sprintf("  %s.topictable-heading-%d { display: table-row !important; }", rows, form),
      sprintf("  %s.topictable-level-%d { --topictable-group: var(--topictable-grid, 0); }", rows, seq_len(form)),
      "}"
    )
  }
  least <- lengths[[n_head + 1L]]
  scroll <- sprintf("@container (width < %s) { .%s { overflow-x: auto; } }", least, class)
  list(class = class, css = c(css, scroll), least = least)
}

# The text of the heading line at the start of each of its groups.
#
# @param x The table's data frame.
# @param topics The topic columns in the line, outer to inner.
# @param opts A `"topictable_options"` object.
# @param escape,minus As in `.escaped_column_text()`.
# @returns A character vector, one element per group.
# @keywords internal
.html_heading_text <- function(x, topics, opts, escape, minus) {
  starts <- which(topic_group_changes(x, topics)[, length(topics)])
  pieces <- lapply(topics, function(name) {
    topic <- x[[name]][starts]
    .typst_topic_pieces(
      escape(name),
      .escaped_column_text(topic, escape, minus, minus_sign = opts$minus_sign),
      opts$topic$labels,
      is.na(topic),
      label_sep = escape(opts$topic$label_sep),
      missing_text = escape(opts$topic$missing_text),
      blank_text = escape(opts$topic$blank_text)
    )
  })
  do.call(paste, c(pieces, list(sep = escape(opts$topic$heading$sep))))
}

# The rows of heading lines with the first `form` topics.
#
# @param x The table's data frame.
# @param topic_cols The topic columns, outer to inner.
# @param form How many topics the lines have.
# @param n_col How many columns the table has with that many topics in the line.
# @param changes The matrix from `topic_group_changes()`.
# @param opts A `"topictable_options"` object.
# @param auto Whether the line is one of several forms the table can have, of
#   which the first has no heading line.
# @returns A character vector with one element per row of the table, `""` where
#   no line is.
# @keywords internal
.html_headings <- function(x, topic_cols, form, n_col, changes, opts, auto) {
  heading <- opts$topic$heading
  starts <- which(changes[, form])
  text <- .html_heading_text(x, topic_cols[seq_len(form)], opts, html_escape, "&minus;")
  align <- heading$align$horizontal
  out <- character(nrow(x))
  out[starts] <- sprintf(
    "<tr%s%s><th%s>%s</th></tr>",
    .html_attrs(
      class = .html_classes(
        "topictable-heading topictable-start",
        if (auto) sprintf("topictable-heading-%d", form) else "",
        ifelse(starts > 1L, "topictable-group", "")
      ),
      style = .css(.html_font(heading$font), "--topictable-fill" = .html_color(heading$fill$color))
    ),
    if (auto) " hidden" else "",
    .html_attrs(colspan = n_col, class = if (is.null(align)) "" else .html_align_class(align)),
    text
  )
  out
}

# The cells of the topic columns: one for each group, over all its rows.
#
# @param x The table's data frame.
# @param topic_cols The topic columns, outer to inner.
# @param shown Which of them are, or can be, columns.
# @param changes The matrix from `topic_group_changes()`.
# @param opts A `"topictable_options"` object.
# @returns A character vector with one element per row.
# @keywords internal
.html_topic_cells <- function(x, topic_cols, shown, changes, opts) {
  n_row <- nrow(x)
  column <- opts$topic$column
  fill <- if (is.null(column$fill$color)) opts$fill$color else column$fill$color
  # A stripe is for the data cells: a topic value can span both.
  if (is.null(fill) && !is.null(opts$fill$stripe)) {
    fill <- "none"
  }
  font <- .html_font(column$font)
  if (!isTRUE(column$font$bold) && !isTRUE(opts$font$bold)) {
    font <- font[names(font) != "font-weight"]
  }
  style <- .css(
    font,
    "--topictable-fill" = .html_color(fill),
    "--topictable-vertical" = column$align$vertical
  )
  align <- if (is.null(column$align$horizontal)) "" else .html_align_class(column$align$horizontal)
  out <- character(n_row)
  for (lvl in shown) {
    starts <- which(changes[, lvl])
    rows <- diff(c(starts, n_row + 1L))
    text <- .html_column_text(x[[topic_cols[[lvl]]]][starts], minus_sign = opts$minus_sign)
    out[starts] <- paste0(out[starts], sprintf(
      "<th%s><div class=\"topictable-value\">%s</div></th>",
      .html_attrs(
        scope = "row",
        rowspan = ifelse(rows > 1L, rows, ""),
        class = .html_classes(
          sprintf("topictable-topic-%d", lvl), align, ifelse(starts + rows > n_row, "topictable-end", "")
        ),
        style = style
      ),
      text
    ))
  }
  out
}

# The HTML source of a table: the table in two `<div>`s, after a `<style>` with
# the rules it needs.
#
# Options are written as CSS custom properties, which the rules read, on the
# element they are for.
#
# @param tt A `topic_table` object.
# @param css Whether to write the `<style>`. Without it a table with a layout
#   of `"auto"` has all its topics as columns.
# @returns A character vector of HTML source lines.
# @keywords internal
.html_table <- function(tt, css = TRUE) {
  x <- tt$x
  opts <- tt$options
  topic_cols <- tt$topic_cols
  data_cols <- setdiff(names(x), topic_cols)
  n_data <- length(data_cols)
  n_topic <- length(topic_cols)
  n_row <- nrow(x)
  header_cols <- tt$header_cols
  layout <- .resolve_topic_layout_for_cols(opts$topic$layout, topic_cols)
  if (!css) {
    layout[layout == "auto"] <- "column"
  }
  forms <- .topic_forms(layout, n_row, n_data)
  auto <- forms$auto
  n_head <- forms$n_head
  shown <- if (auto) seq_len(n_topic) else seq_len(n_topic)[seq_len(n_topic) > n_head]
  widths <- .html_widths(tt$widths, n_data)

  texts <- lapply(data_cols, function(col) {
    .html_column_text(x[[col]], raw = col %in% tt$raw_cols, na_text = opts$na_text, minus_sign = opts$minus_sign)
  })
  is_header_col <- seq_len(n_data) <= header_cols
  side <- ifelse(seq_len(n_data) == header_cols & isTRUE(opts$header$column$rule$show), "topictable-side", "")

  # The column header.
  own_align <- c(
    rep(if (is.null(opts$topic$column$align$horizontal)) "left" else opts$topic$column$align$horizontal, length(shown)),
    tt$align
  )
  head_align <- if (is.null(opts$header$align$horizontal)) own_align else rep(opts$header$align$horizontal, length(own_align))
  col_class <- c(sprintf("topictable-topic-%d", shown), rep("", n_data))
  heads <- sprintf(
    "<th%s>%s</th>",
    .html_attrs(
      scope = "col",
      class = .html_classes(col_class, .html_align_class(head_align), c(rep("", length(shown)), side)),
      style = c(rep("", length(shown)), ifelse(nzchar(widths$least), sprintf("min-width: %s", widths$least), ""))
    ),
    html_escape(c(topic_cols[shown], data_cols))
  )
  header_style <- .css(
    .html_font(opts$header$font),
    display = if (!isTRUE(opts$header$repeating)) "table-row-group",
    "--topictable-fill" = .html_color(opts$header$fill$color),
    "--topictable-vertical" = opts$header$align$vertical,
    "--topictable-padding" = if (!is.null(.html_padding(opts$header$inset))) {
      paste(.html_inset(opts$header$inset, .html_inset(opts$inset)), collapse = " ")
    }
  )

  # The body.
  header_col_style <- .css(
    .html_font(opts$header$column$font),
    "--topictable-fill" = .html_color(opts$header$column$fill$color),
    "--topictable-vertical" = opts$header$column$align$vertical
  )
  cells <- character(n_row)
  for (j in seq_len(n_data)) {
    tag <- if (is_header_col[[j]]) "th" else "td"
    cells <- paste0(cells, sprintf(
      "<%s%s>%s</%s>",
      tag,
      .html_attrs(
        scope = if (is_header_col[[j]]) "row" else "",
        class = .html_classes(.html_align_class(tt$align[[j]]), side[[j]]),
        style = if (is_header_col[[j]]) header_col_style else ""
      ),
      texts[[j]], tag
    ))
  }
  body <- character(0)
  if (n_row > 0L) {
    striped <- !is.null(opts$fill$stripe) & seq_len(n_row) %% 2L == 0L
    row_class <- rep("", n_row)
    lines <- character(n_row)
    first <- seq_len(n_row) == 1L
    if (n_topic > 0L) {
      changes <- topic_group_changes(x, topic_cols)
      cells <- paste0(.html_topic_cells(x, topic_cols, shown, changes, opts), cells)
      # The outermost topic that changes at each row. The rule of a group that a
      # heading line starts is above that line.
      level <- max.col(cbind(changes, TRUE), ties.method = "first")
      grouped <- level <= n_topic & !first & level > if (auto) 0L else n_head
      row_class <- .html_classes(
        ifelse(level <= n_topic & (auto | level > n_head), "topictable-start", ""),
        ifelse(grouped, "topictable-group", ""),
        ifelse(auto & grouped & level <= n_head, sprintf("topictable-level-%d", level), "")
      )
      for (form in if (auto) seq_len(n_head) else n_head[n_head > 0L]) {
        n_col <- n_topic - form + n_data
        lines <- paste0(lines, .html_headings(x, topic_cols, form, n_col, changes, opts, auto))
      }
      first <- changes[, 1L]
    } else {
      row_class <- rep("topictable-start", n_row)
    }
    stripe <- if (is.null(opts$fill$stripe)) "" else .css("--topictable-fill" = .html_color(opts$fill$stripe))
    rows <- sprintf("<tr%s>%s</tr>", .html_attrs(class = row_class, style = ifelse(striped, stripe, "")), cells)
    body <- paste0(ifelse(first, "<tbody>", ""), lines, rows, ifelse(c(first[-1L], TRUE), "</tbody>", ""))
  }

  gutter <- c(opts$gutter$column, opts$gutter$row)
  table_style <- .css(
    width = if (nzchar(widths$table)) widths$table,
    "border-collapse" = if (length(gutter) > 0L) "separate",
    "border-bottom" = if (length(gutter) > 0L && n_row > 0L) "0",
    "border-spacing" = if (length(gutter) > 0L) {
      paste(c(if (is.null(opts$gutter$column)) "0" else opts$gutter$column, if (is.null(opts$gutter$row)) "0" else opts$gutter$row), collapse = " ")
    },
    "--topictable-top" = .html_rule(opts$frame$top, opts$rule),
    "--topictable-header" = .html_rule(opts$header$rule, opts$rule),
    "--topictable-bottom" = .html_rule(opts$frame$bottom, opts$rule),
    "--topictable-side" = if (header_cols > 0L) .html_rule(opts$header$column$rule, opts$rule),
    "--topictable-group" = if (n_topic > 0L) .html_rule(opts$topic$rule, opts$rule, width = "0.5pt"),
    "--topictable-grid" = .html_rule(opts$grid, opts$rule, width = "0.5pt"),
    "--topictable-fill" = .html_color(opts$fill$color),
    "--topictable-vertical" = opts$align$vertical,
    "--topictable-padding" = .html_padding(opts$inset)
  )
  cols <- if (any(nzchar(widths$col))) {
    paste0(
      "<colgroup>",
      paste0(sprintf("<col%s>", .html_attrs(
        class = col_class,
        style = c(rep("", length(shown)), ifelse(nzchar(widths$col), sprintf("width: %s", widths$col), ""))
      )), collapse = ""),
      "</colgroup>"
    )
  }
  space <- if (css) .html_space_css(.html_form_widths(tt, shown, n_head, auto, widths$least))
  c(
    if (css) c("<style>", .html_css(), space$css, "</style>"),
    # The outer element is the space, the inner one what changes with it.
    sprintf("<div%s>", .html_attrs(
      class = "topictable-space",
      # The width of a parent that is as wide as its content, such as a cell of
      # another table, cannot depend on this table's own width.
      style = .css(.html_font(opts$font), "contain-intrinsic-inline-size" = space$least)
    )),
    sprintf("<div%s>", .html_attrs(
      class = .html_classes(
        "topictable",
        if (n_topic > 0L && opts$topic$keep_groups) "topictable-keep" else "",
        if (is.null(space)) "" else space$class
      )
    )),
    # Quarto would rewrite the table and give it the classes of Bootstrap.
    sprintf(
      "<table data-quarto-disable-processing=\"true\" data-quarto-bootstrap=\"false\"%s>",
      .html_attrs(style = table_style)
    ),
    cols,
    sprintf("<thead%s><tr>%s</tr></thead>", .html_attrs(style = header_style), paste(heads, collapse = "")),
    body,
    "</table>",
    "</div>",
    "</div>"
  )
}

# The rules that every table uses.
.html_css <- function() {
  readLines(system.file("css", "topictable.css", package = "topictable", mustWork = TRUE))
}
