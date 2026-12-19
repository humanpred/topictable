# A table as a member of a page wrapper: the table's definitions bound in one
# Typst dictionary, written before the wrapper at the top level, so that the
# wrapper can measure the table in each of its forms and the table itself,
# written later inside Quarto's figure, can be told the wrapper's decision.
#
# Typst evaluates a closure with the variables it saw where it was defined,
# so each member keeps its own table's data and functions, whichever tables
# are defined after it; the definitions of every table are the same ones the
# table has without a wrapper (see `.typst_table_parts()`), bound inside a
# code block instead of at the top level.
#
# The dictionary has:
#
# * `whole(form)`: the table in a form with plain cells (no markers, no
#   asserts, no marks): what the wrapper measures;
# * `topics`, `first`, `last`: the number of topic columns, and the first
#   and last form the table can take (one form for a layout given, every form
#   from all topic columns as columns for "auto");
# * `topic-words`, `topic-values`: the words and the values of each topic
#   column, as the table's own "auto" probe has them;
# * `data-words`: the words of each other column's values; `word-width`, the
#   width of the longest of some words as a body cell shows them (the
#   table's own `topictable-topic-word-width` where it has topic columns, the
#   one its check of them uses);
# * `head-words`: the words of each column's header (topic columns first),
#   measured in the header's row;
# * `line-words`: the words of each topic column's values as a heading line
#   shows them;
# * `names`: the names of the columns, topic columns first;
#   `caption` and `label`;
# * `write(decision)`: the table, written in `decision.form`. With
#   `decision.lenient` (the wrapper's last resort), a topic column that is
#   still a column is written with plain cells, which nothing refuses.
#
# @param parts The table's parts (`.typst_table_parts()`).
# @param name The Typst name of the member, unique among the tables written
#   before one wrapper.
# @param label The table's label, or `NULL`.
# @returns A character vector of Typst source lines.
# @keywords internal
.typst_page_member <- function(parts, name, label = NULL) {
  m <- parts$member
  facts <- c(
    sprintf("    data-words: %s,", .typst_array(m$data_words)),
    sprintf("    head-words: %s,", .typst_array(m$head_words)),
    sprintf("    line-words: %s,", .typst_array(m$line_words)),
    sprintf("    names: %s,", .typst_array(.typst_string(c(m$topic_cols, m$data_cols)))),
    sprintf("    caption: %s, label: %s,", .typst_string_or_none(m$caption), .typst_string_or_none(label))
  )
  if (m$n_topic == 0) {
    call <- parts$call
    call[[1]] <- sub("^#", "", call[[1]])
    return(c(
      sprintf("#let %s = {", name),
      paste0("  let whole = ", call[[1]]),
      paste0("  ", call[-1]),
      "  (",
      "    whole: form => whole, topics: 0, first: 0, last: 0, topic-words: (), topic-values: (),",
      "    word-width: topictable-page-word-width,",
      facts,
      "    write: decision => whole,",
      "  )",
      "}"
    ))
  }
  defs <- parts$defs
  starts <- grepl("^#let topictable-", defs)
  stopifnot(!any(grepl("^#", defs[!starts])))
  defs[starts] <- sub("^#let ", "let ", defs[starts])
  columns <- m$first < m$n_topic
  c(
    sprintf("#let %s = {", name),
    paste0("  ", defs),
    "  (",
    "    whole: form => topictable-topic-table(",
    "      form, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain,",
    "    ),",
    sprintf("    topics: %d, first: %d, last: %d, word-width: topictable-topic-word-width,", m$n_topic, m$first, m$last),
    sprintf(
      "    topic-words: %s, topic-values: topictable-topic-values,",
      if (columns) "topictable-topic-words" else "()"
    ),
    facts,
    "    write: decision => {",
    paste0("      ", .typst_page_member_call(m)),
    "    },",
    "  )",
    "}"
  )
}

# A Typst string literal, or `none` for `NULL`.
.typst_string_or_none <- function(x) {
  if (is.null(x)) "none" else .typst_string(x)
}

# A topic cell function of a member's call: the real one, or in the last
# resort (`strict` false) the plain one, which nothing refuses.
.typst_page_strict <- function(real) {
  sprintf("if strict { %s } else { topictable-topic-plain }", real)
}

# The call of a table with topic columns as a member of a page wrapper: as
# `.typst_topic_auto_call()` writes it, with the form the wrapper decided in
# place of the one the table finds, for whichever forms the table can take.
#
# @param m The facts of the table (`.typst_table_parts()`'s `member`).
# @returns A character vector of Typst source lines (code, not markup).
# @keywords internal
.typst_page_member_call <- function(m) {
  columns <- m$first < m$n_topic
  keep <- columns && !isFALSE(m$topic_keep)
  line <- if (!m$marked_lines) {
    "topictable-topic-plain"
  } else if (m$asks) {
    "topictable-topic-line.with(id, claim: claim)"
  } else {
    "topictable-topic-line.with(id)"
  }
  plan_head <- if (m$asks) "topictable-topic-head.with(claim: claim)" else "topictable-topic-head"
  plan_line <- if (m$marked_lines && m$asks) {
    "if claim { topictable-topic-line-claim } else { topictable-topic-plain }"
  } else {
    "topictable-topic-plain"
  }
  c(
    "topictable-topic-guard(layout(size => context {",
    "  let form = decision.form",
    "  let strict = not decision.at(\"lenient\", default: false)",
    "  let id = here()",
    if (columns) sprintf("  let starts = topictable-topic-starts(id, %d)", m$rows),
    if (m$asks) {
      c(
        "  let claim = topictable-topic-width(topictable-topic-table(",
        "    form,",
        "    topictable-topic-plain,",
        "    topictable-topic-plain,",
        sprintf("    %s,", if (columns) "topictable-topic-claim" else "topictable-topic-plain"),
        sprintf("    %s,", if (m$marked_lines) "topictable-topic-line-claim" else "topictable-topic-plain"),
        "  )) <= size.width"
      )
    },
    if (columns) sprintf("  let cols = if strict { topictable-topic-narrow(form, size.width, %s, %s) }", plan_head, plan_line),
    if (keep) sprintf("  let plan = if strict { topictable-topic-plan(form, size.width, cols, %s) }", plan_line),
    .typst_topic_record("form", if (m$auto) "auto" else m$asked, m$caption),
    "  topictable-topic-table(",
    "    form,",
    sprintf("    %s,", if (columns) .typst_page_strict("topictable-topic-first") else "topictable-topic-plain"),
    sprintf("    %s,", if (columns) .typst_page_strict("topictable-topic-more") else "topictable-topic-plain"),
    sprintf(
      "    %s,",
      if (columns) .typst_page_strict(if (m$asks) "topictable-topic-head.with(claim: claim)" else "topictable-topic-head") else "topictable-topic-plain"
    ),
    sprintf("    %s,", line),
    if (columns) c(
      "    starts: if strict { starts } else { () },",
      sprintf("    mark: %s,", .typst_page_strict("topictable-topic-mark.with(id)")),
      if (keep) "    plan: plan,"
    ),
    "  )",
    if (m$marked_lines) .typst_topic_line_done(),
    "}))"
  )
}

#' Resolve how a page wrapper chooses its page orientation
#'
#' @param page `NULL` (`"none"`), or `"none"`, `"auto"`, `"portrait"` or
#'   `"landscape"`. See [topic_table_page_open()].
#' @returns A single string.
#' @keywords internal
resolve_typst_page <- function(page = NULL) {
  if (is.null(page)) {
    return("none")
  }
  choices <- c("none", "auto", "portrait", "landscape")
  if (!is.character(page) || length(page) != 1 || is.na(page) || !(page %in% choices)) {
    topictable_abort(
      "`page` must be one of \"none\", \"auto\", \"portrait\" or \"landscape\".",
      "page"
    )
  }
  page
}

#' Resolve the wrap limit of a page wrapper
#'
#' @param limit `NULL` (the default: the ratio of the heights of the text
#'   area of the page as it is and of the page flipped), or a single
#'   positive, finite number. See [topic_table_page_open()].
#' @returns The limit as Typst source: `auto`, or the number.
#' @keywords internal
resolve_typst_page_limit <- function(limit = NULL) {
  if (is.null(limit)) {
    return("auto")
  }
  if (!is.numeric(limit) || length(limit) != 1 || is.na(limit) || !is.finite(limit) || limit <= 0) {
    topictable_abort("`limit` must be a single positive, finite number.", "page_limit")
  }
  format(limit, digits = 15, decimal.mark = ".")
}

#' Wrap a sequence of topic tables in a Typst page-orientation decision
#'
#' Emits the Typst source that opens (`topic_table_page_open()`), marks the
#' position of each table inside (`topic_table_page_slot()`), and closes
#' (`topic_table_page_close()`) a page wrapper around one or more
#' [topic_table()] objects. Arbitrary content (such as Quarto figure divs
#' and footnotes) can stand between the opening, the slots, and the close.
#'
#' @details
#' **The caller's guarantee.** The wrapper must be placed at the top level
#' of the Typst document: not inside a Quarto div (a callout, a layout of
#' columns), a list, or a Typst block, box, grid or page header. Typst
#' refuses to change the page inside any of these, with the compile error
#' `"page configuration is not allowed inside of containers"`, which stops
#' the document, and Typst cannot tell from inside the wrapper where it is.
#' Where a table goes on the document's own page the wrapper writes no page
#' and nothing fails, so the error comes only with a table that changes the
#' page.
#'
#' The wrapper chooses the orientation of the pages its tables are on once
#' for all of them, so that tables with the same columns look alike. The
#' tables, together with anything written around their slots inside the
#' wrapper (captions, footnotes), are decided when the document is compiled,
#' from the page's settings and from measuring the tables, never from where
#' anything was laid out:
#'
#' * `"auto"`: the first of these steps that every table passes. The *home*
#'   page is the page as the document sets it where the wrapper is placed;
#'   the *flipped* page is the home page turned (`page(flipped: true)`),
#'   used only where its text is wider than the home page's (so a document
#'   whose page is already landscape never turns a table's page).
#'   1. The home page, every topic column a column (or the layout given):
#'      the table *fits* (no column narrower than the longest word of its
#'      values or of its header, no heading line narrower than the longest
#'      word in it, and no topic value too tall for the page), and it is no
#'      more than `limit` times as tall as it would be on the flipped page.
#'      A table that is not narrowed (nothing in it wraps) passes the last
#'      test without being measured. And where every table fits but one is
#'      over that limit, the tables still stay when together they are no
#'      taller than the home page's text: a table that fits one page is not
#'      turned for wrapping, as a turned page starts and ends its tables on
#'      pages of their own. "Together" is the tables' heights on the home
#'      page and what is written around them inside the wrapper (captions,
#'      footnotes, the space between them), against the page's whole text
#'      height, wherever on a page the tables fall. The record says so
#'      (`one-page: true`).
#'   2. The flipped page, every topic column a column, where the table fits.
#'   3. The home page, with the fewest outer topic columns in the heading
#'      line with which every table fits (with `topic_layout = "auto"`).
#'      All the tables take that same form.
#'   4. The same on the flipped page.
#'   5. The last resort: the flipped page where there is one, with every
#'      topic column that can be in the heading line in it, and nothing
#'      refused: a column or a heading line too narrow for its words lets
#'      them run over, and a topic column that has to stay a column is
#'      written with plain spanning cells and no checks or page-break
#'      repeats.
#' * `"portrait"` or `"landscape"`: the tables are on a page of that
#'   orientation (the home page or the flipped page, whichever it is, where
#'   the page can be turned), in the first form, from every topic column a
#'   column on, in which every table fits there; otherwise in the last
#'   resort's form on that page. Only the orientation is given; the form is
#'   still found by measuring. The step recorded is 1 or 3 on the home page,
#'   2 or 4 on the flipped one, and 5 for the last resort.
#'
#' A page of automatic size in a direction (`width: auto` or `height: auto`)
#' grows with its content that way, so it is never turned, a table on a page
#' of automatic width is never too narrow, and one on a page of automatic
#' height is never too tall: the steps that can still be decided are taken
#' on the home page (1, then 3, then the last resort, without the wrap
#' limit), and the record's orientation is `"auto"`. So is it with
#' `"portrait"` or `"landscape"` there: such a page is never turned, the
#' tables take the first form that fits on it, and the record says `"auto"`.
#'
#' `limit` is the wrap limit of step 1. Its default (`NULL`) is the ratio of
#' the heights of the text on the home page and on the flipped page (about
#' 1.4 on US letter with margins of an inch: (11 - 2) / (8.5 - 2)), so that
#' by default a table stays on the home page unless the flipped page would
#' need fewer pages for it. A larger limit favors the home page, a smaller
#' one the flipped page.
#'
#' The heights and the column widths the decision is made from are worked
#' out as Typst lays the table out: each column's width without bounds is
#' measured once (its column header in the header's row of a table and its
#' body cells in a body row of a table, so that rules of the document for
#' tables and for that row apply), the widths Typst then gives
#' the columns in the page's width are worked out from them as Typst works
#' them out, and the table's height is measured at those widths (only the
#' one wrapping column, where one column wraps and the others are one line).
#' Under Typst 0.14.2 and 0.15.1 these are the whole table measured, to
#' 0.001pt, also under rules of the document for tables and for the column
#' header's row (bold, smaller, larger text). Under such a rule the words of
#' a topic column's values are measured as the body shows them, by the
#' decision and by the table's own check of a column too narrow alike (one
#' definition), so a form the decision takes is never refused because of the
#' rule.
#'
#' A table whose widths cannot be worked out is measured whole instead,
#' which is exact and slower: one with a `widths` value, or in a document
#' with a `column-gutter` or `row-gutter` for tables or with insets that are
#' not lengths. A
#' raw cell that is a `table.cell` of its own is read as its body when it
#' only styles itself (`fill`, `stroke`, `align`). One that sets something
#' that can change its size (an inset) is also read as its body, as a lower
#' bound: its table, a plain table too, is decided from what can be read of
#' it, so a table too wide even so moves on through the steps, and what
#' cannot be known is taken to fit. One that spans rows or columns leaves
#' the others' columns unknown: its table fits where none of its topic
#' columns is a column (as the `"auto"` topic layout takes such a table),
#' nothing more of it being checked. The record of such tables says `none`
#' for whether they overrun: not checked.
#'
#' Each wrapper says what it decided, in one element of metadata that shows
#' nothing (`query(<topictable-page>)` in Typst): the layout asked for, the
#' step taken, whether step 1 was taken by the one-page rule although a
#' table was over the wrap limit (`one-page`), the orientation, and for each
#' table its caption, its form and whether it overruns (only the last resort
#' lets a column or a heading line overrun).
#'
#' A PDF/UA-1 document with turned pages compiles under Typst 0.14.2 and
#' 0.15.1; it has not been checked with a validator.
#'
#' @param tables A non-empty list of [topic_table()] objects.
#' @param labels `NULL` (no labels), a character vector (or all-`NA` atomic
#'   vector) of the same length as `tables`, or a list of the same length
#'   whose elements are non-empty strings, `NA`, or `NULL`. `NA` (in a vector
#'   or as a list element) means no label; empty or blank strings are
#'   refused.
#' @param page How the wrapper chooses page orientation: `"auto"` (the
#'   default), `"portrait"`, or `"landscape"`.
#' @param limit The wrap limit of `"auto"`: a single positive, finite
#'   number, or `NULL` (the default) for the ratio of the heights of the
#'   text on the home page and on the flipped page.
#' @param index A single positive whole number (1-indexed) identifying the
#'   table slot in the wrapper.
#' @returns
#' * `topic_table_page_open()` returns a character vector of Typst source
#'   lines that define the wrapper, its members, and open the wrapper block.
#' * `topic_table_page_slot()` returns a single line of Typst source for the
#'   `index`-th table slot.
#' * `topic_table_page_close()` returns a single line of Typst source (`"]"`)
#'   that closes the wrapper block.
#' @examples
#' t1 <- topic_table(data.frame(x = 1:2, y = c("a", "b")), caption = "First")
#' t2 <- topic_table(data.frame(x = 3:4, y = c("c", "d")), caption = "Second")
#' head(topic_table_page_open(list(t1, t2), labels = c("tbl-1", "tbl-2")))
#' topic_table_page_slot(1)
#' topic_table_page_close()
#' @export
topic_table_page_open <- function(tables, labels = NULL, page = "auto", limit = NULL) {
  if (!is.list(tables) || is.data.frame(tables) || length(tables) == 0) {
    topictable_abort("`tables` must be a non-empty list of `topic_table` objects.", "tables")
  }
  if (!all(vapply(tables, inherits, logical(1), "topic_table"))) {
    topictable_abort("Every element of `tables` must be a `topic_table` object.", "tables")
  }
  labels <- validate_page_labels(labels, length(tables))
  page <- resolve_typst_page(page)
  if (identical(page, "none")) {
    topictable_abort("`page` must be one of \"auto\", \"portrait\" or \"landscape\".", "page")
  }
  limit <- resolve_typst_page_limit(limit)
  parts <- lapply(tables, .typst_table_parts)
  .typst_page_open(parts, labels, page, limit)
}

# Validate and normalize `labels` for `topic_table_page_open()`.
#
# @param labels `NULL`, a character or all-`NA` atomic vector, or a list of
#   non-empty strings, `NA`, or `NULL`.
# @param n The number of tables.
# @returns A list of length `n`, each element a non-empty string or `NULL`.
# @keywords internal
validate_page_labels <- function(labels, n) {
  if (is.null(labels)) {
    return(rep(list(NULL), n))
  }
  if (is.atomic(labels) && !is.character(labels) && length(labels) > 0 && all(is.na(labels))) {
    labels <- rep(NA_character_, length(labels))
  }
  if (is.character(labels)) {
    if (length(labels) != n) {
      topictable_abort("`labels` must be NULL or have the same length as `tables`.", "labels")
    }
    labels <- lapply(labels, function(lbl) if (is.na(lbl)) NULL else lbl)
  }
  if (!is.list(labels) || is.data.frame(labels)) {
    topictable_abort("`labels` must be NULL, a character vector, or a list of non-empty strings, NA, or NULL.", "labels")
  }
  if (length(labels) != n) {
    topictable_abort("`labels` must be NULL or have the same length as `tables`.", "labels")
  }
  labels <- lapply(labels, function(lbl) {
    if (is.null(lbl) || (is.atomic(lbl) && length(lbl) == 1 && is.na(lbl))) {
      NULL
    } else if (is.character(lbl) && length(lbl) == 1 && !.typst_is_blank(lbl)) {
      lbl
    } else {
      topictable_abort("Each element of `labels` must be a non-empty string, NA, or NULL.", "labels")
    }
  })
  # A label names one place in the document, so two tables cannot share one.
  given <- unlist(labels)
  if (anyDuplicated(given)) {
    topictable_abort(
      sprintf("`labels` names a label more than once: %s", paste(sQuote(unique(given[duplicated(given)])), collapse = ", ")),
      "labels"
    )
  }
  labels
}

#' @rdname topic_table_page_open
#' @export
topic_table_page_slot <- function(index) {
  ok <- is.numeric(index) && length(index) == 1 && !is.na(index) && is.finite(index) &&
    index >= 1 && index == round(index)
  if (!ok) {
    topictable_abort("`index` must be a single positive whole number (1 or greater).", "slot_index")
  }
  .typst_page_slot(as.integer(index))
}

#' @rdname topic_table_page_open
#' @export
topic_table_page_close <- function() {
  .typst_page_close()
}

# The Typst source that opens a page wrapper around tables: the functions
# of the wrapper (`inst/typst/topictable-page.typ`), a member for each table
# (see `.typst_page_member()`), and the call of the wrapper, whose body is
# everything written until `.typst_page_close()`. Each table is written
# inside the body as a slot (`.typst_page_slot()`), which the wrapper
# replaces with the table in the form it decided.
#
# @param parts The parts of each table (`.typst_table_parts()`), a list.
# @param labels The label of each table (`NULL` elements for none).
# @param page,limit The resolved `page` and `limit`.
# @returns A character vector of Typst source lines (without the fence).
# @keywords internal
.typst_page_open <- function(parts, labels, page, limit) {
  lib <- readLines(system.file("typst", "topictable-page.typ", package = "topictable", mustWork = TRUE), encoding = "UTF-8")
  member_names <- sprintf("topictable-page-member-%d", seq_along(parts))
  members <- unlist(lapply(seq_along(parts), function(i) .typst_page_member(parts[[i]], member_names[[i]], labels[[i]])))
  c(
    lib,
    members,
    sprintf("#topictable-page(%s, asked: %s, limit: %s)[", .typst_array(member_names), .typst_string(page), limit)
  )
}

# The Typst source that stands for the `index`-th table (from 1) in a page
# wrapper's body: an element of metadata, which shows nothing by itself and
# which the wrapper replaces with the table.
.typst_page_slot <- function(index) {
  sprintf("#metadata(%d)<topictable-page-slot>", index - 1L)
}

# The Typst source that closes a page wrapper.
.typst_page_close <- function() {
  "]"
}
