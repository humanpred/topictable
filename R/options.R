#' Create a complete `topictable` options tree
#'
#' Constructs and validates a `"topictable_options"` object containing all
#' presentation, styling, topic, page, and figure options for a table. Options
#' may be supplied either as nested option-group objects (such as
#' [topictable_options_font()] or [topictable_options_header()]), as plain
#' named lists, as scalar shorthands (such as `topic_rule = TRUE` or
#' `header_fill = "grey95"`), or as flattened underscore-separated names in
#' `...` (such as `header_column_rule_width = 1`).
#'
#' When the same option is specified at multiple levels (for example inside a
#' nested group object and again as a flattened argument in an outer call), the
#' outermost call always wins, including when the outer call passes an explicit
#' `NULL` to clear a leaf or reset a subgroup.
#'
#' Session-wide defaults can be configured with
#' `options(topictable.options = topictable_options(...))` (or a plain named
#' list).
#'
#' @param na_text Display text for `NA` body cells: `NULL` or `NA` (default:
#'   `NULL`, empty cell), or a single non-blank string.
#' @param minus_sign Whether to replace hyphen-minus (`"-"`) with the Unicode
#'   minus sign in numeric columns (default: `TRUE`).
#' @param rule Table-wide default rule styling (`show` disallowed): a
#'   [topictable_options_rule()] object, a named list, or `NULL` for defaults
#'   (`style = "solid"`, `width = NULL`, `color = NULL`).
#' @param frame Top and bottom frame rules: a [topictable_options_frame()]
#'   object, a named list, or `NULL` for defaults (`top$show = TRUE`,
#'   `bottom$show = TRUE`).
#' @param grid Cell grid stroke rules: a [topictable_options_rule()] object, a
#'   named list, a logical shorthand for `show`, or `NULL` for defaults
#'   (`show = FALSE`).
#' @param font Table-wide font options: a [topictable_options_font()] object, a
#'   named list, or `NULL` for defaults (all `NULL`, inherit from document).
#' @param fill Table-wide background fill and row striping: a
#'   [topictable_options_fill()] object, a named list, a color shorthand, or
#'   `NULL` for defaults (`color = NULL`, `stripe = NULL`).
#' @param align Table-wide alignment (`horizontal` disallowed): a
#'   [topictable_options_align()] object, a named list, or `NULL` for defaults
#'   (`numeric = "right"`, `other = "left"`, `vertical = NULL`).
#' @param inset Table-wide cell padding: a [topictable_options_inset()] object,
#'   a named list, a length/vector shorthand, or `NULL` for defaults (all
#'   `NULL`).
#' @param gutter Table-wide column and row gutter spacing: a
#'   [topictable_options_gutter()] object, a named list, or `NULL` for defaults
#'   (`column = NULL`, `row = NULL`).
#' @param header Column header and row-header column options: a
#'   [topictable_options_header()] object, a named list, or `NULL` for defaults
#'   (`repeating = TRUE`, `font$bold = TRUE`, `rule$show = TRUE`,
#'   `column$rule$show = TRUE`).
#' @param topic Topic column, heading-line, rule, and group-keeping options: a
#'   [topictable_options_topic()] object, a named list, or `NULL` for defaults
#'   (`layout = "column"`, `labels = FALSE`, `label_sep = ": "`,
#'   `continued = "(continued)"`, `missing_text = "(missing)"`,
#'   `blank_text = "(blank)"`, `keep_groups = TRUE`,
#'   `keep_groups_min_fill = 0.5`, `rule$show = FALSE`, `rule$width = "0.5pt"`,
#'   `column$font$bold = FALSE`, `column$align$horizontal = "left"`,
#'   `heading$repeating = TRUE`, `heading$sep = ", "`,
#'   `heading$font$bold = TRUE`, `heading$align$horizontal = "left"`).
#' @param page Page orientation wrapper options: a [topictable_options_page()]
#'   object, a named list, or `NULL` for defaults (`orientation = "auto"`,
#'   `limit = NULL`).
#' @param figure Quarto figure rule options: a [topictable_options_figure()]
#'   object, a named list, or `NULL` for defaults (`breakable = TRUE`,
#'   `caption_sticky = TRUE`, `caption_position = "top"`).
#' @param ... Flattened options routed by subgroup prefix (for example
#'   `font_face = "Arial"`, `topic_rule = TRUE`, `header_column_rule_width = 1`).
#' @param .base Optional base `"topictable_options"` object or named list whose
#'   values are inherited before applying explicit arguments.
#' @param .disallowed Character vector of root option or subgroup names
#'   disallowed in this call (default: `character(0)`).
#' @returns An object of class `c("topictable_options",
#'   "topictable_options_group")`.
#' @examples
#' topictable_options()
#' topictable_options(font_face = "Arial", font_size = 9, topic_rule = TRUE)
#'
#' house <- topictable_options(
#'   font = topictable_options_font(face = "Arial", size = 9.5),
#'   header_fill = "grey95",
#'   header_column_rule_width = 1
#' )
#' update(house, font_size = 8.5, topic_rule = TRUE)
#' @export
topictable_options <- function(na_text = NULL, minus_sign = TRUE, rule = NULL,
                               frame = NULL, grid = NULL, font = NULL,
                               fill = NULL, align = NULL, inset = NULL,
                               gutter = NULL, header = NULL, topic = NULL,
                               page = NULL, figure = NULL, ..., .base = NULL,
                               .disallowed = character(0)) {
  .options_group_entry("root", match.call(), environment(), list(...), .base, .disallowed)
}

#' Coerce a list or options object to `topictable_options`
#'
#' Converts `NULL`, an existing `"topictable_options"` object (re-validating
#' every leaf and subgroup), or a plain named list (nested, flattened, or
#' mixed) into a validated `"topictable_options"` object.
#'
#' @param x `NULL`, a `"topictable_options"` object, or a plain named list of
#'   options (using nested lists, flattened option names, pre-built subgroup
#'   objects, or a combination).
#' @param .base Optional base `"topictable_options"` object or named list onto
#'   which `x` is merged when `x` is `NULL` or a plain list. Ignored when `x`
#'   is already a `"topictable_options"` object.
#' @returns A validated object of class `c("topictable_options",
#'   "topictable_options_group")`.
#' @examples
#' as_topictable_options(list(font_face = "Arial", topic_rule = TRUE))
#' as_topictable_options(list(header = list(column = list(rule = list(width = 1)))))
#'
#' opts <- topictable_options(font_size = 9, topic_rule = TRUE)
#' identical(as_topictable_options(as.list(opts)), opts)
#' @export
as_topictable_options <- function(x, .base = NULL) {
  base_opts <- NULL
  if (!is.null(.base)) {
    if (inherits(.base, "topictable_options")) {
      base_opts <- .revalidate_root_options(.base)
    } else if (.is_plain_list(.base)) {
      .validate_plain_list_names(.base, ".base")
      base_opts <- .resolve_options_group(
        group = "root",
        explicit = .base,
        base = NULL,
        slot_defaults = .option_group_specs[["root"]]$defaults,
        disallowed = character(0),
        path = "",
        is_root_tree = TRUE
      )
    } else {
      topictable_abort(
        "`.base` must be NULL, a `topictable_options` object, or a named list.",
        "options"
      )
    }
  }

  if (is.null(x)) {
    return(if (is.null(base_opts)) topictable_options() else base_opts)
  }

  if (inherits(x, "topictable_options")) {
    return(.revalidate_root_options(x))
  }

  if (inherits(x, "topictable_options_group")) {
    grp <- attr(x, "group")
    root_subs <- .spec_names(.option_group_specs[["root"]]$subgroups)
    hint <- if (is.character(grp) && length(grp) == 1L && grp %in% root_subs) {
      sprintf(" Wrap it with `topictable_options(%s = x)`.", grp)
    } else {
      ""
    }
    topictable_abort(
      sprintf("`x` is a subgroup options object (`%s`), not a `topictable_options` object.%s", class(x)[[1L]], hint),
      "options"
    )
  }

  if (.is_plain_list(x)) {
    .validate_plain_list_names(x, "x")
    return(.resolve_options_group(
      group = "root",
      explicit = x,
      base = base_opts,
      slot_defaults = .option_group_specs[["root"]]$defaults,
      disallowed = character(0),
      path = "",
      is_root_tree = TRUE
    ))
  }

  topictable_abort(
    "`x` must be NULL, a `topictable_options` object, or a named list.",
    "options"
  )
}

#' Update, format, print, and convert option-group objects
#'
#' S3 methods shared by [topictable_options()] and all option-group
#' constructors (`"topictable_options_group"`):
#'
#' * `update()` returns a new validated options object with `...` overrides
#'   applied on top of `object`.
#' * `format()` returns a character vector displaying only modified or set
#'   options by default (`all = FALSE`), or the full option tree (`all = TRUE`).
#' * `print()` writes `format(x, all = all)` with `cat()` and returns `x`
#'   invisibly.
#' * `as.list()` converts an option-group object recursively into a plain
#'   nested R list.
#'
#' @param object,x A `"topictable_options_group"` object (including
#'   `"topictable_options"`).
#' @param all Logical scalar (`FALSE` by default). When `TRUE`, display every
#'   option including unset (`NULL`) leaves, marking modified options with `*`.
#' @param ... For `update()`, named option overrides (direct or flattened).
#'   Unused by `format()`, `print()`, and `as.list()`.
#' @returns
#' * `update()` returns an updated object of the same option-group class.
#' * `format()` returns a character vector of display lines.
#' * `print()` returns `x` invisibly.
#' * `as.list()` returns a plain nested named list.
#' @examples
#' opts <- topictable_options(font_face = "Arial", topic_rule = TRUE)
#' print(opts)
#' update(opts, font_size = 9)
#' as.list(topictable_options_font(face = "Arial"))
#' @exportS3Method stats::update
update.topictable_options_group <- function(object, ...) {
  group <- attr(object, "group")
  if (!is.character(group) || length(group) != 1L || !(group %in% names(.option_group_specs))) {
    topictable_abort("`object` is not a valid `topictable_options_group` object.", "options")
  }
  dots <- list(...)
  .validate_dots_names(dots, character(0), group)
  spec <- .option_group_specs[[group]]
  slot_defaults <- attr(object, "slot_defaults")
  if (is.null(slot_defaults)) {
    slot_defaults <- spec$defaults
  }
  disallowed <- attr(object, "disallowed")
  if (is.null(disallowed)) {
    disallowed <- character(0)
  }
  .resolve_options_group(
    group = group,
    explicit = dots,
    base = object,
    slot_defaults = slot_defaults,
    disallowed = disallowed,
    path = "",
    is_root_tree = identical(group, "root")
  )
}

#' @rdname update.topictable_options_group
#' @export
format.topictable_options_group <- function(x, all = FALSE, ...) {
  if (is.object(all) || !is.logical(all) || length(all) != 1L || is.na(all)) {
    topictable_abort("`all` must be a single TRUE or FALSE.", "options")
  }
  group <- attr(x, "group")
  if (!is.character(group) || length(group) != 1L || !(group %in% names(.option_group_specs))) {
    topictable_abort("`x` is not a valid `topictable_options_group` object.", "options")
  }
  spec <- .option_group_specs[[group]]
  slot_defaults <- attr(x, "slot_defaults")
  if (is.null(slot_defaults)) {
    slot_defaults <- spec$defaults
  }
  disallowed <- attr(x, "disallowed")
  if (is.null(disallowed)) {
    disallowed <- character(0)
  }
  defaults <- .resolve_options_group(
    group = group,
    explicit = list(),
    base = NULL,
    slot_defaults = slot_defaults,
    disallowed = disallowed,
    path = "",
    is_root_tree = identical(group, "root")
  )
  cls <- spec$class

  # Pure leaf group with all-NULL defaults uses concise "<n> set" display.
  is_pure_leaf <- length(spec$subgroups) == 0L &&
    all(vapply(.spec_names(spec$leaves), function(lf) is.null(defaults[[lf]]), logical(1)))

  if (is_pure_leaf) {
    return(.format_pure_leaf_group(x, defaults, spec, disallowed, cls, all))
  }

  n_mod <- .count_option_diffs(x, defaults, group, disallowed)
  if (all) {
    header <- if (n_mod > 0L) {
      sprintf("<%s> (%d modified)", cls, n_mod)
    } else {
      sprintf("<%s> (defaults)", cls)
    }
    body <- .format_option_tree(x, defaults, group, disallowed, indent = "  ", mode = "all")
    return(c(header, body))
  }

  if (n_mod > 0L) {
    header <- sprintf("<%s> (%d modified)", cls, n_mod)
    body <- .format_option_tree(x, defaults, group, disallowed, indent = "  ", mode = "diff")
    footer <- "# Use print(x, all = TRUE) to show all options."
    return(c(header, body, footer))
  }

  header <- sprintf("<%s> (defaults)", cls)
  body <- .format_option_tree(x, defaults, group, disallowed, indent = "  ", mode = "non_null")
  footer <- "# Unset (NULL) options omitted; use print(x, all = TRUE) to show all options."
  c(header, body, footer)
}

#' @rdname update.topictable_options_group
#' @export
print.topictable_options_group <- function(x, all = FALSE, ...) {
  cat(format(x, all = all, ...), sep = "\n")
  invisible(x)
}

#' @rdname update.topictable_options_group
#' @export
as.list.topictable_options_group <- function(x, ...) {
  .options_to_plain_list(x)
}

# ==============================================================================
# Session default resolver (used by table/page/figure entry points)
# ==============================================================================

# Resolve a `options` argument against `getOption("topictable.options")`:
# - A `"topictable_options"` object replaces the session default verbatim
#   (after re-validation).
# - `NULL` returns the session default (or package defaults when unset).
# - A plain named list merges recursively onto the session default.
#
# @param options `NULL`, a `"topictable_options"` object, or a plain named list.
# @returns A validated `"topictable_options"` object.
# @keywords internal
.resolve_table_options <- function(options = NULL) {
  if (inherits(options, "topictable_options")) {
    return(as_topictable_options(options))
  }
  session <- getOption("topictable.options")
  session_opts <- if (is.null(session)) {
    topictable_options()
  } else {
    as_topictable_options(session)
  }
  if (is.null(options)) {
    return(session_opts)
  }
  if (.is_plain_list(options)) {
    return(as_topictable_options(options, .base = session_opts))
  }
  topictable_abort(
    "`options` must be NULL, a `topictable_options` object, or a named list.",
    "options"
  )
}

# ==============================================================================
# Shared dispatcher and recursive group resolver
# ==============================================================================

# Return the names of a spec vector or list, normalizing NULL to character(0).
.spec_names <- function(x) {
  nms <- names(x)
  if (is.null(nms)) character(0) else nms
}

# Shared entry point for all 14 exported option-group constructors.
.options_group_entry <- function(group, call, env, dots, .base, .disallowed) {
  spec <- .option_group_specs[[group]]
  formal_names <- c(.spec_names(spec$leaves), .spec_names(spec$subgroups))
  call_names <- names(call)
  supplied <- if (length(call_names) > 1L) {
    intersect(call_names[-1L], formal_names)
  } else {
    character(0)
  }
  explicit_formals <- stats::setNames(
    lapply(supplied, get, envir = env, inherits = FALSE),
    supplied
  )
  .validate_dots_names(dots, supplied, group)
  .resolve_options_group(
    group = group,
    explicit = c(explicit_formals, dots),
    base = .base,
    slot_defaults = spec$defaults,
    disallowed = .disallowed,
    path = "",
    is_root_tree = identical(group, "root")
  )
}

# Shared recursive dispatcher and validator for every option group.
.resolve_options_group <- function(group, explicit = list(), base = NULL,
                                   slot_defaults = list(),
                                   disallowed = character(0), path = "",
                                   is_root_tree = FALSE) {
  spec <- .option_group_specs[[group]]
  leaf_names <- .spec_names(spec$leaves)
  sub_names <- .spec_names(spec$subgroups)
  all_names <- c(leaf_names, sub_names)

  # 1. Validate `.disallowed`.
  disallowed <- .validate_disallowed(disallowed, all_names, group)

  # 2. Validate and unpack `base`. A plain list base is resolved strictly first
  # so disallowed entries in it still error and explicit args cleanly win over it.
  base_obj <- .unpack_base(base, group, spec, slot_defaults, disallowed, path, is_root_tree)

  # 3. Partition `explicit` into direct leaves, direct subgroups, and routed
  # subgroup overrides using longest prefix matching.
  direct_leaves <- list()
  direct_subs <- list()
  routed_subs <- stats::setNames(lapply(sub_names, function(s) list()), sub_names)

  for (nm in names(explicit)) {
    val <- explicit[[nm]]
    if (nm %in% leaf_names) {
      direct_leaves[nm] <- list(val)
    } else if (nm %in% sub_names) {
      direct_subs[nm] <- list(val)
    } else {
      cand <- sub_names[startsWith(nm, paste0(sub_names, "_"))]
      if (length(cand) == 0L) {
        topictable_abort(sprintf("Unknown option `%s%s`.", path, nm), "options")
      }
      cand <- cand[order(nchar(cand), decreasing = TRUE)]
      if (length(cand) > 1L && nchar(cand[[1L]]) == nchar(cand[[2L]])) {
        topictable_abort(sprintf("Ambiguous option `%s%s`.", path, nm), "options")
      }
      s <- cand[[1L]]
      rest <- substr(nm, nchar(s) + 2L, nchar(nm))
      if (!nzchar(rest)) {
        topictable_abort(sprintf("Unknown option `%s%s`.", path, nm), "options")
      }
      if (rest %in% names(routed_subs[[s]])) {
        topictable_abort(sprintf("Duplicate option `%s%s`.", path, nm), "options")
      }
      routed_subs[[s]][rest] <- list(val)
    }
  }

  # 4. Resolve each leaf in spec order.
  out <- list()
  set_fields <- character(0)

  for (lf in leaf_names) {
    full_name <- paste0(path, lf)
    in_disallowed <- lf %in% disallowed
    has_explicit <- lf %in% names(direct_leaves)
    has_base <- lf %in% base_obj$set

    if (in_disallowed) {
      if (has_explicit && !.is_unset(direct_leaves[[lf]])) {
        topictable_abort(
          sprintf("`%s` is not allowed in this option group.", full_name),
          c("disallowed", "options")
        )
      }
      out[lf] <- list(NULL)
      next
    }

    eff_default <- if (lf %in% names(slot_defaults)) {
      slot_defaults[[lf]]
    } else {
      spec$defaults[[lf]]
    }

    if (has_explicit) {
      raw_val <- direct_leaves[[lf]]
    } else if (has_base) {
      raw_val <- base_obj$values[[lf]]
    } else {
      raw_val <- eff_default
    }

    resolved <- .run_leaf_validator(spec$leaves[[lf]], raw_val, full_name, leaf_class = lf)
    out[lf] <- list(resolved)

    if (is_root_tree) {
      if (!identical(resolved, eff_default)) {
        set_fields <- c(set_fields, lf)
      }
    } else if (has_explicit || has_base) {
      set_fields <- c(set_fields, lf)
    }
  }

  # 5. Resolve each subgroup recursively in spec order.
  reset_subs <- character(0)

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    child_spec <- .option_group_specs[[sub_spec$group]]
    child_path <- paste0(path, s, "_")
    in_disallowed <- s %in% disallowed
    has_direct <- s %in% names(direct_subs)
    routed <- routed_subs[[s]]

    if (in_disallowed) {
      routed_non_unset <- length(routed) > 0L && any(!vapply(routed, .is_unset, logical(1)))
      if ((has_direct && !.is_unset(direct_subs[[s]])) || routed_non_unset) {
        topictable_abort(
          sprintf("`%s%s` is not allowed in this option group.", path, s),
          c("disallowed", "options")
        )
      }
      out[s] <- list(NULL)
      next
    }

    # Merge any nested slot defaults propagated from the parent slot.
    child_slot_defaults <- sub_spec$defaults
    if (s %in% names(slot_defaults) && is.list(slot_defaults[[s]])) {
      child_slot_defaults <- .merge_slot_defaults(child_slot_defaults, slot_defaults[[s]])
    }

    # Layer 2: child subgroup inherited from parent `.base`.
    child_base <- if (!is.null(base_obj$values[[s]])) base_obj$values[[s]] else NULL
    if (s %in% base_obj$reset && !has_direct) {
      reset_subs <- c(reset_subs, s)
    }

    # Layer 3: direct subgroup argument.
    direct_explicit <- list()
    if (has_direct) {
      dval <- direct_subs[[s]]
      if (.is_unset(dval)) {
        child_base <- NULL
        reset_subs <- c(reset_subs, s)
      } else if (inherits(dval, child_spec$class)) {
        child_base <- .overlay_group_base(child_base, dval, sub_spec$group)
      } else if (inherits(dval, "topictable_options_group")) {
        topictable_abort(
          sprintf(
            "`%s%s` must be a `%s` object or a named list, not a `%s` object.",
            path, s, child_spec$class, class(dval)[[1L]]
          ),
          c(paste0(path, s), "options")
        )
      } else if (.is_plain_list(dval)) {
        .validate_plain_list_names(dval, paste0(path, s))
        direct_explicit <- dval
      } else {
        direct_explicit <- .coerce_subgroup_shorthand(dval, sub_spec$group, paste0(path, s))
      }
    }

    # Layer 4/5: routed overrides take precedence over direct_explicit.
    child_explicit <- direct_explicit
    for (rnm in names(routed)) {
      child_explicit[rnm] <- list(routed[[rnm]])
    }

    child_val <- .resolve_options_group(
      group = sub_spec$group,
      explicit = child_explicit,
      base = child_base,
      slot_defaults = child_slot_defaults,
      disallowed = sub_spec$disallowed,
      path = child_path,
      is_root_tree = is_root_tree
    )
    out[s] <- list(child_val)
  }

  attr_slot_defaults <- if (!identical(slot_defaults, spec$defaults)) slot_defaults else NULL
  attr_disallowed <- if (length(disallowed) > 0L) disallowed else NULL
  attr_reset <- if (!is_root_tree && length(reset_subs) > 0L) unique(reset_subs) else NULL

  structure(
    out,
    set = set_fields,
    group = group,
    reset = attr_reset,
    slot_defaults = attr_slot_defaults,
    disallowed = attr_disallowed,
    class = unique(c(spec$class, "topictable_options_group"))
  )
}

# ==============================================================================
# Dispatcher helper functions
# ==============================================================================

# Validate `...` argument names: must be named, non-blank, unique, and not
# collide with supplied formal arguments.
.validate_dots_names <- function(dots, supplied, group) {
  if (length(dots) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(dots)
  if (is.null(nms) || any(is.na(nms) | .is_blank_string(nms))) {
    topictable_abort("All option arguments in `...` must be named with non-blank names.", "options")
  }
  if (anyDuplicated(nms) > 0L) {
    dup <- unique(nms[duplicated(nms)])
    topictable_abort(
      sprintf("Duplicate option argument(s): %s.", paste(encodeString(dup, quote = "\""), collapse = ", ")),
      "options"
    )
  }
  clash <- intersect(nms, supplied)
  if (length(clash) > 0L) {
    topictable_abort(
      sprintf("Duplicate option argument(s): %s.", paste(encodeString(clash, quote = "\""), collapse = ", ")),
      "options"
    )
  }
  invisible(NULL)
}

# Validate names of a plain option list.
.validate_plain_list_names <- function(x, arg) {
  if (length(x) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(x)
  if (is.null(nms) || any(is.na(nms) | .is_blank_string(nms))) {
    topictable_abort(sprintf("`%s` must be a named list with non-blank names.", arg), "options")
  }
  if (anyDuplicated(nms) > 0L) {
    dup <- unique(nms[duplicated(nms)])
    topictable_abort(
      sprintf("`%s` has duplicate option name(s): %s.", arg, paste(encodeString(dup, quote = "\""), collapse = ", ")),
      "options"
    )
  }
  invisible(NULL)
}

# Validate `.disallowed`: NULL or character vector of valid field names.
.validate_disallowed <- function(disallowed, all_names, group) {
  if (is.null(disallowed)) {
    return(character(0))
  }
  if (is.object(disallowed) || !is.character(disallowed) || anyNA(disallowed) ||
      any(.is_blank_string(disallowed))) {
    topictable_abort("`.disallowed` must be a character vector without missing or blank values.", "options")
  }
  unknown <- setdiff(disallowed, all_names)
  if (length(unknown) > 0L) {
    topictable_abort(
      sprintf(
        "`.disallowed` names unknown option(s) for `%s`: %s.",
        .option_group_specs[[group]]$constructor,
        paste(encodeString(unknown, quote = "\""), collapse = ", ")
      ),
      "options"
    )
  }
  unique(unname(disallowed))
}

# Validate and unpack `.base` (NULL, matching options-group object, or plain list).
.unpack_base <- function(base, group, spec, slot_defaults, disallowed, path, is_root_tree) {
  if (is.null(base)) {
    return(list(values = list(), set = character(0), reset = character(0)))
  }
  if (inherits(base, spec$class)) {
    if (!is.list(base)) {
      topictable_abort(sprintf("`.base` is not a valid `%s` object.", spec$class), "options")
    }
    if (identical(group, "root")) {
      base <- .revalidate_root_options(base)
    }
    base_set <- attr(base, "set")
    if (is.null(base_set)) {
      base_set <- character(0)
    }
    base_reset <- attr(base, "reset")
    if (is.null(base_reset)) {
      base_reset <- character(0)
    }
    return(list(values = unclass(base), set = base_set, reset = base_reset))
  }
  if (.is_plain_list(base)) {
    .validate_plain_list_names(base, ".base")
    resolved <- .resolve_options_group(
      group = group,
      explicit = base,
      base = NULL,
      slot_defaults = slot_defaults,
      disallowed = disallowed,
      path = path,
      is_root_tree = is_root_tree
    )
    return(list(
      values = unclass(resolved),
      set = attr(resolved, "set"),
      reset = if (is.null(attr(resolved, "reset"))) character(0) else attr(resolved, "reset")
    ))
  }
  topictable_abort(
    sprintf("`.base` must be NULL, a `%s` object, or a named list.", spec$class),
    "options"
  )
}

# Recursively merge nested slot default lists (`over_def` wins over `base_def`).
.merge_slot_defaults <- function(base_def, over_def) {
  out <- base_def
  for (nm in names(over_def)) {
    val <- over_def[[nm]]
    if (nm %in% names(out) && is.list(out[[nm]]) && is.list(val)) {
      out[nm] <- list(.merge_slot_defaults(out[[nm]], val))
    } else {
      out[nm] <- list(val)
    }
  }
  out
}

# Overlay explicitly set fields of a pre-built subgroup object `over_g` onto an
# existing base subgroup object `base_g` so unset fields do not clobber inherited
# or slot defaults.
.overlay_group_base <- function(base_g, over_g, group) {
  if (is.null(base_g)) {
    return(over_g)
  }
  spec <- .option_group_specs[[group]]
  leaf_names <- .spec_names(spec$leaves)
  sub_names <- .spec_names(spec$subgroups)

  base_set <- attr(base_g, "set")
  if (is.null(base_set)) base_set <- character(0)
  over_set <- attr(over_g, "set")
  if (is.null(over_set)) over_set <- character(0)
  over_reset <- attr(over_g, "reset")
  if (is.null(over_reset)) over_reset <- character(0)
  base_reset <- attr(base_g, "reset")
  if (is.null(base_reset)) base_reset <- character(0)

  out <- list()
  combined_set <- character(0)
  for (lf in leaf_names) {
    if (lf %in% over_set) {
      out[lf] <- list(over_g[[lf]])
      combined_set <- c(combined_set, lf)
    } else if (lf %in% base_set) {
      out[lf] <- list(base_g[[lf]])
      combined_set <- c(combined_set, lf)
    } else {
      out[lf] <- list(base_g[[lf]])
    }
  }

  combined_reset <- character(0)
  for (s in sub_names) {
    sub_group <- spec$subgroups[[s]]$group
    if (s %in% over_reset) {
      out[s] <- list(over_g[[s]])
      combined_reset <- c(combined_reset, s)
    } else if (is.null(over_g[[s]])) {
      out[s] <- list(base_g[[s]])
      if (s %in% base_reset) {
        combined_reset <- c(combined_reset, s)
      }
    } else {
      out[s] <- list(.overlay_group_base(base_g[[s]], over_g[[s]], sub_group))
    }
  }

  structure(
    out,
    set = combined_set,
    group = group,
    reset = if (length(combined_reset) > 0L) combined_reset else NULL,
    class = unique(c(spec$class, "topictable_options_group"))
  )
}

# Coerce scalar or named-vector shorthands passed directly to a subgroup slot
# into an explicit child list so the subgroup's canonical validator runs.
.coerce_subgroup_shorthand <- function(val, group, full_name) {
  err_class <- unique(c(full_name, "options"))
  if (identical(group, "rule")) {
    if (!is.object(val) && is.logical(val) && length(val) == 1L && !is.na(val)) {
      return(list(show = unname(val)))
    }
    topictable_abort(
      sprintf("`%s` must be NULL, a `topictable_options_rule` object, a named list, or a single TRUE/FALSE.", full_name),
      err_class
    )
  }
  if (identical(group, "fill")) {
    if (inherits(val, "topictable_color") ||
        (!is.object(val) && is.character(val) && length(val) == 1L && !is.na(val))) {
      return(list(color = val))
    }
    topictable_abort(
      sprintf("`%s` must be NULL, a `topictable_options_fill` object, a named list, or a single color.", full_name),
      err_class
    )
  }
  if (identical(group, "align")) {
    if (!is.object(val) && is.character(val) && length(val) == 1L && !is.na(val)) {
      return(list(horizontal = unname(val)))
    }
    topictable_abort(
      sprintf("`%s` must be NULL, a `topictable_options_align` object, a named list, or a single alignment string.", full_name),
      err_class
    )
  }
  if (identical(group, "inset")) {
    if (!is.object(val) && (is.numeric(val) || is.character(val))) {
      if (is.null(names(val)) && length(val) == 1L) {
        return(list(all = unname(val)))
      }
      if (!is.null(names(val)) && length(val) >= 1L) {
        lst <- as.list(val)
        .validate_plain_list_names(lst, full_name)
        return(lst)
      }
    }
    topictable_abort(
      sprintf(
        "`%s` must be NULL, a `topictable_options_inset` object, a named list, a single length, or a named length vector.",
        full_name
      ),
      err_class
    )
  }
  topictable_abort(
    sprintf("`%s` must be NULL, a `%s` object, or a named list.", full_name, .option_group_specs[[group]]$class),
    err_class
  )
}

# Re-validate an existing `"topictable_options"` object, catching any
# post-construction mutations to leaves, subgroups, names, or disallowed slots.
.revalidate_root_options <- function(x) {
  if (!is.list(x)) {
    topictable_abort("`x` is not a valid `topictable_options` object.", "options")
  }
  plain <- .options_to_plain_list(x)
  .validate_plain_list_names(plain, "x")
  .resolve_options_group(
    group = "root",
    explicit = plain,
    base = NULL,
    slot_defaults = .option_group_specs[["root"]]$defaults,
    disallowed = character(0),
    path = "",
    is_root_tree = TRUE
  )
}

# Recursively strip `"topictable_options_group"` classes into plain named lists.
.options_to_plain_list <- function(x) {
  if (!inherits(x, "topictable_options_group") || !is.list(x)) {
    return(x)
  }
  nms <- names(x)
  out <- lapply(unclass(x), .options_to_plain_list)
  names(out) <- nms
  out
}

# ==============================================================================
# Formatting helpers for `format()` and `print()`
# ==============================================================================

# Format a single leaf option value for compact printing.
.format_option_value <- function(val) {
  if (is.null(val)) {
    return("NULL")
  }
  if (inherits(val, "topictable_color")) {
    hex <- as.character(val)
    inp <- attr(val, "input")
    if (!is.null(inp) && is.character(inp) && length(inp) == 1L && !is.na(inp) &&
        !startsWith(inp, "#") && !identical(tolower(inp), hex)) {
      return(sprintf("%s (%s)", encodeString(hex, quote = "\""), encodeString(inp, quote = "\"")))
    }
    return(encodeString(hex, quote = "\""))
  }
  if (is.logical(val) && length(val) == 1L) {
    return(if (val) "TRUE" else "FALSE")
  }
  if (is.numeric(val) && length(val) == 1L) {
    return(.format_option_number(val))
  }
  if (is.character(val)) {
    nms <- names(val)
    if (length(val) == 1L && is.null(nms)) {
      return(encodeString(val, quote = "\""))
    }
    if (is.null(nms)) {
      return(sprintf("c(%s)", paste(encodeString(val, quote = "\""), collapse = ", ")))
    }
    parts <- sprintf("%s = %s", nms, encodeString(val, quote = "\""))
    return(sprintf("c(%s)", paste(parts, collapse = ", ")))
  }
  paste(deparse(val), collapse = " ")
}

# Format a pure leaf group (all standalone defaults NULL).
.format_pure_leaf_group <- function(x, defaults, spec, disallowed, cls, all) {
  leaf_names <- setdiff(.spec_names(spec$leaves), disallowed)
  set_fields <- attr(x, "set")
  if (is.null(set_fields)) {
    set_fields <- character(0)
  }
  active <- leaf_names[vapply(leaf_names, function(lf) !is.null(x[[lf]]) || lf %in% set_fields, logical(1))]
  n_set <- length(active)

  if (all) {
    header <- if (n_set > 0L) sprintf("<%s> (%d set)", cls, n_set) else sprintf("<%s> (defaults)", cls)
    lines <- vapply(
      leaf_names,
      function(lf) {
        prefix <- if (lf %in% active) "* " else "  "
        sprintf("%s%s: %s", prefix, lf, .format_option_value(x[[lf]]))
      },
      character(1),
      USE.NAMES = FALSE
    )
    return(c(header, lines))
  }

  if (n_set == 0L) {
    return(c(
      sprintf("<%s> (defaults)", cls),
      "# All options unset (NULL); use print(x, all = TRUE) to show all options."
    ))
  }

  header <- sprintf("<%s> (%d set)", cls, n_set)
  lines <- vapply(
    active,
    function(lf) sprintf("  %s: %s", lf, .format_option_value(x[[lf]])),
    character(1),
    USE.NAMES = FALSE
  )
  c(header, lines, "# Use print(x, all = TRUE) to show all options.")
}

# Count leaves in `x` that differ from `defaults`, ignoring disallowed slots.
.count_option_diffs <- function(x, defaults, group, disallowed) {
  spec <- .option_group_specs[[group]]
  leaf_names <- setdiff(.spec_names(spec$leaves), disallowed)
  sub_names <- setdiff(.spec_names(spec$subgroups), disallowed)

  n <- 0L
  for (lf in leaf_names) {
    if (!identical(x[[lf]], defaults[[lf]])) {
      n <- n + 1L
    }
  }
  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    n <- n + .count_option_diffs(x[[s]], defaults[[s]], sub_spec$group, sub_spec$disallowed)
  }
  n
}

# Recursively format an option tree in one of three modes:
# - `"diff"`: only branches and leaves that differ from `defaults`
# - `"non_null"`: only branches and leaves with non-NULL values
# - `"all"`: every allowed leaf and subgroup, prefixing modified leaves with `*`
.format_option_tree <- function(x, defaults, group, disallowed, indent, mode) {
  spec <- .option_group_specs[[group]]
  leaf_names <- setdiff(.spec_names(spec$leaves), disallowed)
  sub_names <- setdiff(.spec_names(spec$subgroups), disallowed)
  lines <- character(0)

  for (lf in leaf_names) {
    val <- x[[lf]]
    def <- defaults[[lf]]
    changed <- !identical(val, def)
    if (identical(mode, "diff") && !changed) {
      next
    }
    if (identical(mode, "non_null") && is.null(val)) {
      next
    }
    val_str <- .format_option_value(val)
    if (identical(mode, "diff")) {
      lines <- c(lines, sprintf("%s%s: %s (default: %s)", indent, lf, val_str, .format_option_value(def)))
    } else if (identical(mode, "non_null")) {
      lines <- c(lines, sprintf("%s%s: %s", indent, lf, val_str))
    } else {
      if (changed) {
        star_indent <- if (nchar(indent) >= 2L) paste0(substr(indent, 1L, nchar(indent) - 2L), "* ") else "* "
        lines <- c(lines, sprintf("%s%s: %s (default: %s)", star_indent, lf, val_str, .format_option_value(def)))
      } else {
        lines <- c(lines, sprintf("%s%s: %s", indent, lf, val_str))
      }
    }
  }

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    sub_lines <- .format_option_tree(
      x[[s]], defaults[[s]], sub_spec$group, sub_spec$disallowed,
      indent = paste0(indent, "  "), mode = mode
    )
    if (length(sub_lines) > 0L) {
      lines <- c(lines, sprintf("%s%s:", indent, s), sub_lines)
    }
  }

  lines
}
