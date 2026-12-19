# Pattern matching characters that display no visible glyph (ASCII/Unicode
# whitespace, control characters, and format characters).
.option_blank_chars <- "[\\s\\p{Z}\\p{Cc}\\p{Cf}]"

# Test whether a character vector's elements contain no visible characters.
.is_blank_string <- function(x) {
  !nzchar(.trim_blank(x))
}

# Remove leading and trailing invisible/blank characters from strings.
.trim_blank <- function(x) {
  gsub(sprintf("^%s+|%s+$", .option_blank_chars, .option_blank_chars), "", x, perl = TRUE)
}

# Test whether a value represents the uniform "unset" sentinel (`NULL` or a
# plain scalar `NA`, excluding `NaN` and S3 objects).
.is_unset <- function(x) {
  is.null(x) || (
    !is.object(x) &&
      is.atomic(x) &&
      length(x) == 1L &&
      is.na(x) &&
      !(is.numeric(x) && is.nan(x))
  )
}

# Test whether `x` is a plain (non-S3) R list.
.is_plain_list <- function(x) {
  is.list(x) && !is.object(x)
}

# Format a finite number cleanly with `.` as decimal mark and no scientific
# notation or trailing fractional zeros, independent of `options(OutDec)`.
.format_option_number <- function(x) {
  if (x == 0) {
    return("0")
  }
  s <- format(x, scientific = FALSE, trim = TRUE, decimal.mark = ".", digits = 12L, drop0trailing = TRUE)
  s <- sub(",", ".", s, fixed = TRUE)
  if (grepl("\\.", s)) {
    s <- sub("0+$", "", s)
    s <- sub("\\.$", "", s)
  }
  s
}

# Dispatch leaf validation by validator key, attaching error classes for the
# full option path, leaf name, validator-specific class (e.g. `"color"`), and
# `"options"`.
.run_leaf_validator <- function(validator, value, arg, leaf_class) {
  err_class <- unique(c(arg, leaf_class, if (identical(validator, "color")) "color", "options"))
  switch(
    validator,
    pos_length = .validate_length(value, arg, err_class, allow_zero = FALSE),
    nonneg_length = .validate_length(value, arg, err_class, allow_zero = TRUE),
    color = .parse_color(value, alpha = NULL, palette = "auto", arg = arg, err_class = err_class),
    halign = .validate_choice(value, c("left", "center", "right"), arg, err_class, optional = TRUE),
    valign = .validate_choice(value, c("top", "middle", "bottom"), arg, err_class, optional = TRUE),
    rule_style = .validate_choice(value, c("solid", "dashed", "dotted"), arg, err_class, optional = TRUE),
    opt_flag = .validate_flag(value, arg, err_class, optional = TRUE),
    flag = .validate_flag(value, arg, err_class, optional = FALSE),
    text = .validate_text(value, arg, err_class, optional = FALSE, trim = FALSE),
    opt_text = .validate_text(value, arg, err_class, optional = TRUE, trim = FALSE),
    opt_text_trimmed = .validate_text(value, arg, err_class, optional = TRUE, trim = TRUE),
    font_face = .validate_font_face(value, arg, err_class),
    topic_layout = .validate_topic_layout_option(value, arg, err_class),
    unit_interval = .validate_unit_interval(value, arg, err_class),
    page_orientation = .validate_choice(value, c("auto", "portrait", "landscape"), arg, err_class, optional = FALSE),
    pos_number = .validate_pos_number(value, arg, err_class),
    caption_position = .validate_choice(value, c("top", "bottom"), arg, err_class, optional = FALSE),
    topictable_abort(sprintf("Unknown option validator %s.", encodeString(validator, quote = "\"")), "options")
  )
}

# Validate a positive (`allow_zero = FALSE`) or non-negative (`allow_zero = TRUE`)
# length: `NULL`/`NA` -> `NULL`; a single finite number formatted in `pt`; or a
# single string `<number><unit>` with unit in `pt`, `mm`, `cm`, `in`, `em`.
.validate_length <- function(x, arg, err_class, allow_zero = FALSE) {
  if (.is_unset(x)) {
    return(NULL)
  }
  kind <- if (allow_zero) "non-negative" else "positive"
  if (!is.object(x) && is.numeric(x)) {
    ok <- length(x) == 1L && !is.na(x) && is.finite(x) && (if (allow_zero) x >= 0 else x > 0)
    if (!ok) {
      topictable_abort(
        sprintf("`%s` must be NULL, NA, a single %s finite number (in pt), or a %s length string.", arg, kind, kind),
        err_class
      )
    }
    return(paste0(.format_option_number(as.numeric(unname(x))), "pt"))
  }
  if (!is.object(x) && is.character(x) && length(x) == 1L && !is.na(x)) {
    raw <- unname(x)
    pat <- "^([0-9]+(\\.[0-9]+)?|\\.[0-9]+)(pt|mm|cm|in|em)$"
    if (grepl(pat, raw)) {
      num_str <- sub("(pt|mm|cm|in|em)$", "", raw)
      unit <- substr(raw, nchar(num_str) + 1L, nchar(raw))
      num <- suppressWarnings(as.numeric(num_str))
      if (!is.na(num) && is.finite(num) && (if (allow_zero) num >= 0 else num > 0)) {
        return(paste0(.format_option_number(num), unit))
      }
    }
  }
  topictable_abort(
    sprintf(
      "`%s` must be NULL, NA, a single %s finite number (in pt), or a %s length string with unit pt, mm, cm, in, or em.",
      arg, kind, kind
    ),
    err_class
  )
}

# Validate a single string against an allowed set of choices.
.validate_choice <- function(x, choices, arg, err_class, optional = FALSE) {
  if (optional && .is_unset(x)) {
    return(NULL)
  }
  if (!is.object(x) && is.character(x) && length(x) == 1L && !is.na(x) && unname(x) %in% choices) {
    return(unname(x))
  }
  opts <- paste(encodeString(choices, quote = "\""), collapse = ", ")
  prefix <- if (optional) "NULL, NA, or one of " else "one of "
  topictable_abort(sprintf("`%s` must be %s%s.", arg, prefix, opts), err_class)
}

# Validate a scalar logical flag (optional or required).
.validate_flag <- function(x, arg, err_class, optional = FALSE) {
  if (optional && .is_unset(x)) {
    return(NULL)
  }
  if (!is.object(x) && is.logical(x) && length(x) == 1L && !is.na(x)) {
    return(unname(x))
  }
  prefix <- if (optional) "NULL, NA, or a single TRUE or FALSE" else "a single TRUE or FALSE"
  topictable_abort(sprintf("`%s` must be %s.", arg, prefix), err_class)
}

# Validate a single non-blank string (optional or required, optionally trimmed).
.validate_text <- function(x, arg, err_class, optional = FALSE, trim = FALSE) {
  if (optional && .is_unset(x)) {
    return(NULL)
  }
  if (!is.object(x) && is.character(x) && length(x) == 1L && !is.na(x)) {
    val <- unname(x)
    if (!.is_blank_string(val)) {
      return(if (trim) .trim_blank(val) else val)
    }
  }
  prefix <- if (optional) "NULL, NA, or a single non-blank string" else "a single non-blank string"
  topictable_abort(sprintf("`%s` must be %s.", arg, prefix), err_class)
}

# Validate `font$face`: `NULL`/`NA`, or a non-empty character vector of
# non-blank font family names without control characters.
.validate_font_face <- function(x, arg, err_class) {
  if (.is_unset(x)) {
    return(NULL)
  }
  if (!is.object(x) && is.character(x) && length(x) >= 1L && !anyNA(x) &&
      !any(.is_blank_string(x)) && !any(grepl("[\\p{Cc}]", x, perl = TRUE))) {
    return(unname(x))
  }
  topictable_abort(
    sprintf("`%s` must be NULL, NA, or a non-empty character vector of non-blank font family names.", arg),
    err_class
  )
}

# Validate `topic$layout`: non-empty character vector of `"column"`, `"header"`,
# or `"auto"`; `"auto"` cannot mix; unnamed length > 1 requires `"header"`
# before `"column"`; named vectors must have unique, non-blank names.
.validate_topic_layout_option <- function(x, arg, err_class) {
  if (is.object(x) || !is.character(x) || length(x) == 0L || anyNA(x) ||
      !all(x %in% c("column", "header", "auto"))) {
    topictable_abort(
      sprintf("`%s` must be \"column\", \"header\", or \"auto\" (a single value or one per topic column).", arg),
      err_class
    )
  }
  if (any(x == "auto") && !all(x == "auto")) {
    topictable_abort(
      sprintf("`%s` cannot mix \"auto\" with \"column\" or \"header\".", arg),
      err_class
    )
  }
  nms <- names(x)
  if (!is.null(nms)) {
    if (any(is.na(nms) | .is_blank_string(nms))) {
      topictable_abort(sprintf("`%s` must name every element or none of them.", arg), err_class)
    }
    if (anyDuplicated(nms) > 0L) {
      dup <- unique(nms[duplicated(nms)])
      topictable_abort(
        sprintf("`%s` names column(s) more than once: %s.", arg, paste(encodeString(dup, quote = "\""), collapse = ", ")),
        err_class
      )
    }
    return(x)
  }
  if (length(x) > 1L && !all(x == "auto")) {
    in_line <- x == "header"
    if (any(in_line[-1L] & !in_line[-length(x)])) {
      topictable_abort(
        sprintf("`%s` must place all \"header\" values before \"column\" values.", arg),
        err_class
      )
    }
  }
  x
}

# Validate a single finite number in `[0, 1]`.
.validate_unit_interval <- function(x, arg, err_class) {
  if (!is.object(x) && is.numeric(x) && length(x) == 1L && !is.na(x) &&
      is.finite(x) && x >= 0 && x <= 1) {
    return(as.numeric(unname(x)))
  }
  topictable_abort(sprintf("`%s` must be a single finite number between 0 and 1.", arg), err_class)
}

# Validate `NULL`/`NA` or a single positive finite number.
.validate_pos_number <- function(x, arg, err_class) {
  if (.is_unset(x)) {
    return(NULL)
  }
  if (!is.object(x) && is.numeric(x) && length(x) == 1L && !is.na(x) &&
      is.finite(x) && x > 0) {
    return(as.numeric(unname(x)))
  }
  topictable_abort(sprintf("`%s` must be NULL, NA, or a single positive finite number.", arg), err_class)
}
