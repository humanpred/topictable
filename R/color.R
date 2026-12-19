# Named colors in Typst's built-in palette (sRGB hex with full opacity).
.typst_named_colors <- c(
  black   = "#000000ff",
  gray    = "#aaaaaaff",
  silver  = "#ddddddff",
  white   = "#ffffffff",
  navy    = "#001f3fff",
  blue    = "#0074d9ff",
  aqua    = "#7fdbffff",
  teal    = "#39ccccff",
  eastern = "#239dadff",
  purple  = "#b10dc9ff",
  fuchsia = "#f012beff",
  maroon  = "#85144bff",
  red     = "#ff4136ff",
  orange  = "#ff851bff",
  yellow  = "#ffdc00ff",
  olive   = "#3d9970ff",
  green   = "#2ecc40ff",
  lime    = "#01ff70ff"
)

#' Create and validate a table color
#'
#' Validates a color specification and normalizes it to a canonical 9-character
#' lowercase `#rrggbbaa` hex string of class `"topictable_color"`. Accepts R
#' named colors (`grDevices::colors()`), Typst named colors, `#RGB` / `#RGBA` /
#' `#RRGGBB` / `#RRGGBBAA` hex strings, Typst `luma()` grayscale strings, or an
#' existing `"topictable_color"` object. `NULL` and `NA` return `NULL` (unset /
#' inherit).
#'
#' For the color names that exist in both R (`grDevices::colors()`) and Typst
#' with different definitions (`"gray"`, `"navy"`, `"blue"`, `"purple"`,
#' `"maroon"`, `"red"`, `"orange"`, `"yellow"`, `"green"`), `palette = "auto"`
#' (the default) resolves R's palette first and falls back to Typst-only names
#' (`"silver"`, `"aqua"`, `"teal"`, `"eastern"`, `"fuchsia"`, `"olive"`,
#' `"lime"`). Use `palette = "typst"` to resolve named colors against Typst's
#' 18-color palette, or `palette = "r"` to restrict named colors to
#' `grDevices::colors()`.
#'
#' @param x A single color string, a `"topictable_color"` object, or `NULL` /
#'   `NA` for unset. Accepted string formats:
#'   * Hex strings: `#RGB`, `#RGBA`, `#RRGGBB`, or `#RRGGBBAA`
#'     (case-insensitive).
#'   * Typst grayscale: `luma(<0..255>)` (integer) or `luma(<0..100>%)`
#'     (numeric percentage).
#'   * Named colors from `grDevices::colors()` and/or Typst's built-in palette,
#'     matched case-insensitively according to `palette`.
#' @param alpha Optional opacity override: `NULL` or `NA` to preserve the
#'   input's opacity (opaque when unspecified), or a single finite number in
#'   `[0, 1]`.
#' @param palette Which named-color palette to consult: `"auto"` (default:
#'   R colors first, then Typst-only names), `"r"` (`grDevices::colors()` only),
#'   or `"typst"` (Typst's 18 named colors only).
#' @returns An object of class `"topictable_color"` (a single lowercase
#'   `#rrggbbaa` string with the original input recorded in its `"input"`
#'   attribute), or `NULL` when `x` is `NULL` or `NA`.
#' @examples
#' topictable_color("steelblue")
#' topictable_color("steelblue", alpha = 0.15)
#' topictable_color("#1f2937")
#' topictable_color("luma(50%)")
#' topictable_color("blue", palette = "typst")
#' topictable_color(NULL)
#' @export
topictable_color <- function(x, alpha = NULL, palette = c("auto", "r", "typst")) {
  .parse_color(x, alpha = alpha, palette = palette, arg = "x", err_class = "color")
}

# Validate and normalize a color specification, reporting errors under `arg`
# and error class suffixes `err_class`.
#
# @param x Color input (string, `"topictable_color"`, `NULL`, or `NA`).
# @param alpha Optional opacity override in `[0, 1]`, or `NULL`/`NA`.
# @param palette Named-color palette choice (`"auto"`, `"r"`, `"typst"`).
# @param arg Argument name used in error messages.
# @param err_class Character vector of error class suffixes passed to
#   `topictable_abort()`.
# @returns A `"topictable_color"` object, or `NULL`.
# @keywords internal
.parse_color <- function(x, alpha = NULL, palette = c("auto", "r", "typst"),
                         arg = "x", err_class = "color") {
  palette <- .validate_color_palette(palette, err_class)
  alpha_byte <- .validate_color_alpha(alpha, err_class)

  if (.is_unset(x)) {
    return(NULL)
  }

  if (inherits(x, "topictable_color")) {
    raw_hex <- unclass(x)
    if (!is.character(raw_hex) || length(raw_hex) != 1L || is.na(raw_hex) ||
        !grepl("^#[0-9a-f]{8}$", raw_hex)) {
      topictable_abort(
        sprintf("`%s` is not a valid `topictable_color` object.", arg),
        err_class
      )
    }
    hex <- unname(raw_hex)
    if (!is.null(alpha_byte)) {
      hex <- paste0(substr(hex, 1L, 7L), alpha_byte)
    }
    orig <- attr(x, "input")
    if (!is.null(orig) && (!is.character(orig) || length(orig) != 1L || is.na(orig))) {
      orig <- NULL
    }
    return(structure(hex, input = orig, class = "topictable_color"))
  }

  if (is.object(x) || !is.character(x) || length(x) != 1L || is.na(x)) {
    topictable_abort(
      sprintf("`%s` must be NULL, NA, a `topictable_color`, or a single color string.", arg),
      err_class
    )
  }

  raw_str <- unname(x)
  if (.is_blank_string(raw_str)) {
    topictable_abort(
      sprintf("`%s` must not be empty or blank; use NULL or NA for unset.", arg),
      err_class
    )
  }

  hex <- .resolve_color_string(raw_str, palette, arg, err_class)
  if (!is.null(alpha_byte)) {
    hex <- paste0(substr(hex, 1L, 7L), alpha_byte)
  }
  structure(hex, input = raw_str, class = "topictable_color")
}

# Validate the `palette` argument to `topictable_color()`.
.validate_color_palette <- function(palette, err_class) {
  if (identical(palette, c("auto", "r", "typst"))) {
    return("auto")
  }
  .validate_choice(palette, c("auto", "r", "typst"), "palette", err_class, optional = FALSE)
}

# Validate the `alpha` argument to `topictable_color()`, returning a 2-digit
# lowercase hex byte or `NULL` when unset.
.validate_color_alpha <- function(alpha, err_class) {
  val <- .validate_unit_interval(alpha, "alpha", err_class, optional = TRUE)
  if (is.null(val)) {
    return(NULL)
  }
  sprintf("%02x", as.integer(round(val * 255)))
}

# Parse a non-blank color string into a lowercase `#rrggbbaa` string.
.resolve_color_string <- function(raw_str, palette, arg, err_class) {
  if (startsWith(raw_str, "#")) {
    return(.parse_hex_color(raw_str, arg, err_class))
  }
  if (grepl("^luma\\(", raw_str)) {
    return(.parse_luma_color(raw_str, arg, err_class))
  }
  .parse_named_color(raw_str, palette, arg, err_class)
}

# Parse `#RGB`, `#RGBA`, `#RRGGBB`, or `#RRGGBBAA` into `#rrggbbaa`.
.parse_hex_color <- function(raw_str, arg, err_class) {
  if (!grepl("^#([0-9a-fA-F]{3}|[0-9a-fA-F]{4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$", raw_str)) {
    topictable_abort(
      sprintf("`%s` has invalid hex color %s; expected #RGB, #RGBA, #RRGGBB, or #RRGGBBAA.", arg, encodeString(raw_str, quote = "\"")),
      err_class
    )
  }
  h <- tolower(substr(raw_str, 2L, nchar(raw_str)))
  n <- nchar(h)
  if (n == 3L) {
    chars <- strsplit(h, "", fixed = TRUE)[[1L]]
    return(paste0("#", paste0(chars, chars, collapse = ""), "ff"))
  }
  if (n == 4L) {
    chars <- strsplit(h, "", fixed = TRUE)[[1L]]
    return(paste0("#", paste0(chars, chars, collapse = "")))
  }
  if (n == 6L) {
    return(paste0("#", h, "ff"))
  }
  paste0("#", h)
}

# Parse Typst `luma(<0..255>)` or `luma(<0..100>%)` into `#rrggbbaa`.
.parse_luma_color <- function(raw_str, arg, err_class) {
  pct_pat <- "^luma\\([ \t]*([0-9]+(?:\\.[0-9]+)?|\\.[0-9]+)[ \t]*%[ \t]*\\)$"
  int_pat <- "^luma\\([ \t]*([0-9]+)[ \t]*\\)$"
  if (grepl(pct_pat, raw_str, perl = TRUE)) {
    num_str <- sub(pct_pat, "\\1", raw_str, perl = TRUE)
    pct <- suppressWarnings(as.numeric(num_str))
    if (is.na(pct) || !is.finite(pct) || pct < 0 || pct > 100) {
      topictable_abort(
        sprintf("`%s` has out-of-range percentage in %s; expected 0%% to 100%%.", arg, encodeString(raw_str, quote = "\"")),
        err_class
      )
    }
    v <- as.integer(round(pct / 100 * 255))
    return(sprintf("#%02x%02x%02xff", v, v, v))
  }
  if (grepl(int_pat, raw_str)) {
    num_str <- sub(int_pat, "\\1", raw_str)
    v <- suppressWarnings(as.numeric(num_str))
    if (is.na(v) || !is.finite(v) || v < 0 || v > 255 || v != floor(v)) {
      topictable_abort(
        sprintf("`%s` has out-of-range grayscale value in %s; expected an integer from 0 to 255.", arg, encodeString(raw_str, quote = "\"")),
        err_class
      )
    }
    vi <- as.integer(v)
    return(sprintf("#%02x%02x%02xff", vi, vi, vi))
  }
  topictable_abort(
    sprintf("`%s` has invalid `luma()` color %s; expected `luma(<0..255>)` or `luma(<0..100>%%)`.", arg, encodeString(raw_str, quote = "\"")),
    err_class
  )
}

# Resolve a named color against R and/or Typst palettes.
.parse_named_color <- function(raw_str, palette, arg, err_class) {
  key <- tolower(raw_str)
  r_colors <- grDevices::colors()

  if (palette %in% c("auto", "r") && key %in% r_colors) {
    rgba <- grDevices::col2rgb(key, alpha = TRUE)
    return(sprintf("#%02x%02x%02x%02x", rgba[1L, 1L], rgba[2L, 1L], rgba[3L, 1L], rgba[4L, 1L]))
  }
  if (palette %in% c("auto", "typst") && key %in% names(.typst_named_colors)) {
    return(.typst_named_colors[[key]])
  }

  topictable_abort(
    sprintf("`%s` has unknown color %s for palette \"%s\".", arg, encodeString(raw_str, quote = "\""), palette),
    err_class
  )
}

# Emit a Typst `rgb("#rrggbbaa")` call for a validated `"topictable_color"`.
#
# @param col A `"topictable_color"` object.
# @returns A single Typst color expression string.
# @keywords internal
.typst_color <- function(col) {
  sprintf("rgb(%s)", .typst_string(as.character(col)))
}

# Format a `"topictable_color"` object as `#rrggbbaa` (optionally quoted),
# appending the original non-hex input name or `luma()` string when present.
.format_color_display <- function(x, quote_hex = FALSE) {
  hex <- as.character(x)
  hex_disp <- if (quote_hex) encodeString(hex, quote = "\"") else hex
  inp <- attr(x, "input")
  if (!is.null(inp) && is.character(inp) && length(inp) == 1L && !is.na(inp) &&
      !startsWith(inp, "#") && !identical(tolower(inp), hex)) {
    return(sprintf("%s (%s)", hex_disp, encodeString(inp, quote = "\"")))
  }
  hex_disp
}

#' Format, print, and convert a `topictable_color`
#'
#' Convert a [topictable_color()] object to its lowercase `#rrggbbaa` hex
#' string (`as.character()`), format it for display (`format()`), or print it
#' (`print()`).
#'
#' @param x A `"topictable_color"` object.
#' @param ... Unused; present for S3 method compatibility.
#' @returns
#' * `as.character()` returns the bare 9-character `#rrggbbaa` string.
#' * `format()` returns a display string showing `#rrggbbaa` (and the original
#'   name or `luma()` expression when constructed from one).
#' * `print()` writes the formatted string with `cat()` and returns `x`
#'   invisibly.
#' @examples
#' col <- topictable_color("steelblue")
#' as.character(col)
#' format(col)
#' print(col)
#' @export
as.character.topictable_color <- function(x, ...) {
  as.character(unclass(x))
}

#' @rdname as.character.topictable_color
#' @export
format.topictable_color <- function(x, ...) {
  .format_color_display(x, quote_hex = FALSE)
}

#' @rdname as.character.topictable_color
#' @export
print.topictable_color <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}
