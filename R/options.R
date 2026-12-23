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
#' outermost call always wins. `NA` is the only "none": passing `NA` for a
#' leaf that can be unset sets it to none (unset / inherit, or no mark for `topic_continued`),
#' and passing `NA` for a subgroup (such as `header_font = NA` or
#' `header = NA`) resets that subgroup to its slot defaults (for example,
#' `header_font = NA` restores `header$font$bold = TRUE` and clears the other
#' header font fields). A leaf that always has a value (a flag, a choice, or a
#' text such as `topic_label_sep`) refuses `NA`. `NULL` is an option not given: it keeps the value from
#' `.base` or the default, exactly as if the argument were left out. To
#' restore a single leaf to its default without resetting sibling leaves in its
#' group, pass its default value explicitly (for example
#' `header_font_bold = TRUE`).
#'
#' Session-wide defaults can be configured with
#' `options(topictable.options = topictable_options(...))` (or a plain named
#' list).
#'
#' @param ... Flattened options routed by subgroup prefix (for example
#'   `font_face = "Arial"`, `topic_rule = TRUE`, `header_column_rule_width = 1`).
#'   Placed first so option names are matched exactly without partial matching.
#' @param na_text Display text for `NA` body cells: `NA` (default:
#'   `NA`, empty cell), or a single non-blank string.
#' @param minus_sign Whether to replace hyphen-minus (`"-"`) with the Unicode
#'   minus sign in numeric columns (default: `TRUE`).
#' @param rule Table-wide default rule styling (`show` disallowed): a
#'   [topictable_options_rule()] object, a named list, or `NA` for defaults
#'   (`style = "solid"`, `width = NA`, `color = NA`).
#' @param frame Top and bottom frame rules: a [topictable_options_frame()]
#'   object, a named list, or `NA` for defaults (`top$show = TRUE`,
#'   `bottom$show = TRUE`).
#' @param grid Cell grid stroke rules: a [topictable_options_rule()] object, a
#'   named list, a logical shorthand for `show`, or `NA` for defaults
#'   (`show = FALSE`).
#' @param font Table-wide font options: a [topictable_options_font()] object, a
#'   named list, or `NA` for defaults (all `NA`, inherit from document).
#' @param fill Table-wide background fill and row striping: a
#'   [topictable_options_fill()] object, a named list, a color shorthand, or
#'   `NA` for defaults (`color = NA`, `stripe = NA`). In a topic table,
#'   `stripe` fills only data cells; spanning topic-column cells stay unfilled
#'   unless `topic_column_fill` is set.
#' @param align Table-wide alignment (`horizontal` disallowed): a
#'   [topictable_options_align()] object, a named list, or `NA` for defaults
#'   (`numeric = "right"`, `other = "left"`, `vertical = NA`).
#' @param inset Table-wide cell padding: a [topictable_options_inset()] object,
#'   a named list, a length/vector shorthand, or `NA` for defaults (all
#'   `NA`).
#' @param gutter Table-wide column and row gutter spacing: a
#'   [topictable_options_gutter()] object, a named list, or `NA` for defaults
#'   (`column = NA`, `row = NA`).
#' @param header Column header and row-header column options: a
#'   [topictable_options_header()] object, a named list, or `NA` for defaults
#'   (`repeating = TRUE`, `font$bold = TRUE`, `rule$show = TRUE`,
#'   `column$rule$show = TRUE`).
#' @param topic Topic column, heading-line, rule, and group-keeping options: a
#'   [topictable_options_topic()] object, a named list, or `NA` for defaults
#'   (`layout = "column"`, `labels = FALSE`, `label_sep = ": "`,
#'   `continued = "(continued)"`, `missing_text = "(missing)"`,
#'   `blank_text = "(blank)"`, `keep_groups = TRUE`,
#'   `keep_groups_min_fill = 0.5`, `rule$show = FALSE`,
#'   `column$font$bold = FALSE`, `column$align$horizontal = "left"`,
#'   `heading$repeating = TRUE`, `heading$sep = ", "`,
#'   `heading$font$bold = TRUE`, `heading$align$horizontal = "left"`). When
#'   `rule$show` is `TRUE`, `rule$width` inherits table-wide `rule$width` if
#'   set, else `"0.5pt"`.
#' @param page Page orientation wrapper options: a [topictable_options_page()]
#'   object, a named list, or `NA` for defaults (`orientation = "auto"`,
#'   `limit = NA`).
#' @param figure Quarto figure rule options: a [topictable_options_figure()]
#'   object, a named list, or `NA` for defaults (`breakable = TRUE`,
#'   `caption_sticky = TRUE`, `caption_position = "top"`).
#' @param .base Optional base `"topictable_options"` object or named list whose
#'   values are inherited before applying explicit arguments. Disallowed options
#'   present in `.base` are ignored.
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
#'   header_font_face = "Arial",
#'   header_font_bold = FALSE,
#'   header_fill = "grey95",
#'   header_column_rule_width = 1
#' )
#' update(house, font_size = 8.5, topic_rule = TRUE)
#'
#' # Clear a single leaf with NA (unset / inherit):
#' update(house, header_font_bold = NA)
#'
#' # Reset a whole subgroup back to its slot defaults:
#' update(house, header_font = NA)
#'
#' # Restore one leaf to its default without resetting sibling leaves:
#' update(house, header_font_bold = TRUE)
#' @export
topictable_options <- function(..., na_text = NULL, minus_sign = TRUE,
                               rule = NULL, frame = NULL, grid = NULL,
                               font = NULL, fill = NULL, align = NULL,
                               inset = NULL, gutter = NULL, header = NULL,
                               topic = NULL, page = NULL, figure = NULL,
                               .base = NULL, .disallowed = character(0)) {
  .options_group_entry("root", match.call(), environment(), list(...), .base, .disallowed)
}

#' Coerce a list or options object to `topictable_options`
#'
#' S3 generic converting `NULL` (defaults), an existing `"topictable_options"`
#' object (re-validating every leaf and subgroup), or a plain named list
#' (nested, flattened, or mixed) into a validated `"topictable_options"`
#' object.
#'
#' @param x `NULL`, a `"topictable_options"` object, or a plain named list of
#'   options (using nested lists, flattened option names, pre-built subgroup
#'   objects, or a combination).
#' @param .base Optional base `"topictable_options"` object or named list onto
#'   which `x` is merged when `x` is `NULL` or a plain list. Ignored when `x`
#'   is already a `"topictable_options"` object.
#' @param ... Additional arguments passed to S3 methods (currently unused).
#' @returns A validated object of class `c("topictable_options",
#'   "topictable_options_group")`.
#' @seealso [as_topictable_options_rule()] for subgroup coercion generics.
#' @examples
#' as_topictable_options(list(font_face = "Arial", topic_rule = TRUE))
#' as_topictable_options(list(header = list(column = list(rule = list(width = 1)))))
#'
#' opts <- topictable_options(font_size = 9, topic_rule = TRUE)
#' identical(as_topictable_options(as.list(opts)), opts)
#' @export
as_topictable_options <- function(x, .base = NULL, ...) {
  UseMethod("as_topictable_options")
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
#'   nested R list. It also holds, always as `NULL`, the options its group does
#'   not allow (such as `header$fill$stripe`).
#'
#' @param object,x A `"topictable_options_group"` object (including
#'   `"topictable_options"`).
#' @param all Logical scalar (`FALSE` by default). When `TRUE`, display every
#'   option including unset (`NA`) leaves, marking modified options with `*`.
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
  meta <- .group_meta(object, "object")
  dots <- list(...)
  .validate_option_names(dots)
  .resolve_group_top(
    meta$group,
    explicit = dots,
    base = object,
    slot_defaults = meta$slot_defaults,
    disallowed = meta$disallowed
  )
}

#' @rdname update.topictable_options_group
#' @export
format.topictable_options_group <- function(x, all = FALSE, ...) {
  all <- .validate_flag(all, "all", "options", optional = FALSE)
  meta <- .group_meta(x, "x")
  defaults <- .resolve_group_top(
    meta$group,
    slot_defaults = meta$slot_defaults,
    disallowed = meta$disallowed
  )
  cls <- meta$spec$class
  is_pure_leaf <- length(meta$spec$subgroups) == 0L &&
    all(vapply(unclass(defaults), is.null, logical(1)))
  set_fields <- if (is_pure_leaf && !is.null(attr(x, "set"))) attr(x, "set") else character(0)
  n_changed <- .count_option_diffs(x, defaults, meta$group, meta$disallowed, set_fields = set_fields)
  label <- if (is_pure_leaf) "set" else "modified"

  if (all) {
    header <- if (n_changed > 0L) {
      sprintf("<%s> (%d %s)", cls, n_changed, label)
    } else {
      sprintf("<%s> (defaults)", cls)
    }
    body <- .format_option_tree(
      x, defaults, meta$group, meta$disallowed,
      indent = "  ", mode = "all",
      show_default = !is_pure_leaf, set_fields = set_fields
    )
    return(c(header, body))
  }

  if (n_changed == 0L) {
    return(sprintf("<%s> (all options at default; use print(x, all = TRUE) to show all)", cls))
  }

  header <- sprintf("<%s> (%d %s)", cls, n_changed, label)
  body <- .format_option_tree(
    x, defaults, meta$group, meta$disallowed,
    indent = "  ", mode = "diff",
    show_default = !is_pure_leaf, set_fields = set_fields
  )
  c(header, body, "# Use print(x, all = TRUE) to show all options.")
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
# Session default resolver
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

# Resolve `options` against the session default and apply flattened `...`
# option overrides on top (outermost wins).
#
# @param options `NULL`, a `"topictable_options"` object, or a plain named list.
# @param dots Named list of flattened option overrides from `...`.
# @param disallowed Root leaves and groups that do not apply where the options
#   are used: given in `...` they are an error; from `options` or the session
#   default they are dropped.
# @returns A validated `"topictable_options"` object.
# @keywords internal
.resolve_call_options <- function(options = NULL, dots = list(), disallowed = character(0)) {
  base <- .resolve_table_options(options)
  if (length(dots) == 0L && length(disallowed) == 0L) {
    return(base)
  }
  .validate_option_names(dots)
  .resolve_group_top("root", explicit = dots, base = base, disallowed = disallowed)
}

# The root options and groups other than `group`, for the `disallowed` argument
# of a function that only that group applies to.
.options_except <- function(group) {
  spec <- .option_group_specs$root
  setdiff(c(.spec_names(spec$leaves), .spec_names(spec$subgroups)), group)
}

# ==============================================================================
# Shared dispatcher and recursive group resolver
# ==============================================================================

# Return the names of a spec vector or list, normalizing NULL to character(0).
.spec_names <- function(x) {
  nms <- names(x)
  if (is.null(nms)) character(0) else nms
}

# Extract validated group metadata, slot defaults, and disallowed names from a
# `"topictable_options_group"` object.
.group_meta <- function(x, arg = "x") {
  group <- attr(x, "group")
  if (!is.character(group) || length(group) != 1L || !(group %in% names(.option_group_specs))) {
    topictable_abort(sprintf("`%s` is not a valid `topictable_options_group` object.", arg), "options")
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
  list(
    group = group,
    spec = spec,
    slot_defaults = slot_defaults,
    disallowed = disallowed
  )
}

# Resolve a top-level option group (empty path; root tree when `group == "root"`).
.resolve_group_top <- function(group = "root", explicit = list(), base = NULL,
                               slot_defaults = .option_group_specs[[group]]$defaults,
                               disallowed = character(0),
                               track_diffs_only = identical(group, "root")) {
  .resolve_options_group(
    group = group,
    explicit = explicit,
    base = base,
    slot_defaults = slot_defaults,
    disallowed = disallowed,
    path = "",
    is_root_tree = identical(group, "root"),
    track_diffs_only = track_diffs_only
  )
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
  .validate_option_names(dots, supplied = supplied)
  .resolve_group_top(
    group = group,
    explicit = c(explicit_formals, dots),
    base = .base,
    disallowed = .disallowed
  )
}

# Shared recursive dispatcher and validator for every option group.
.resolve_options_group <- function(group, explicit = list(), base = NULL,
                                   slot_defaults = list(),
                                   disallowed = character(0), path = "",
                                   is_root_tree = FALSE,
                                   track_diffs_only = is_root_tree) {
  spec <- .option_group_specs[[group]]
  leaf_names <- .spec_names(spec$leaves)
  sub_names <- .spec_names(spec$subgroups)
  all_names <- c(leaf_names, sub_names)

  # Validate `.disallowed` against this group's leaves and subgroups.
  disallowed <- .validate_disallowed(disallowed, all_names, group)

  # Coerce `.base` through the group's `as_topictable_options*` generic and
  # unpack it as an object base; disallowed fields inherited from `.base` are
  # dropped silently below.
  base_obj <- .unpack_base(base, group, spec)

  # An explicit `NULL` is an option not given: it keeps the `.base` or default
  # value. Only `NA` sets an option to none.
  explicit <- explicit[!vapply(explicit, is.null, logical(1))]

  # Partition explicit arguments into direct leaves, direct subgroups, and
  # prefix-routed subgroup overrides using longest prefix matching.
  direct_leaves <- list()
  direct_subs <- list()
  routed_subs <- stats::setNames(rep(list(list()), length(sub_names)), sub_names)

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

  # Resolve each leaf in specification order.
  out <- list()
  set_fields <- character(0)

  for (lf in leaf_names) {
    full_name <- paste0(path, lf)
    in_disallowed <- lf %in% disallowed
    has_explicit <- lf %in% names(direct_leaves)
    has_base <- lf %in% base_obj$set

    if (in_disallowed) {
      if (has_explicit) {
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

    if (track_diffs_only) {
      # A leaf given as NA is recorded as set even where none is its default,
      # so it still clears a `.base` when the object is mounted elsewhere.
      if (!identical(resolved, eff_default) || (has_explicit && .is_unset(raw_val))) {
        set_fields <- c(set_fields, lf)
      }
    } else if (has_explicit || has_base) {
      set_fields <- c(set_fields, lf)
    }
  }

  # Resolve each subgroup recursively in specification order.
  reset_subs <- character(0)

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    child_spec <- .option_group_specs[[sub_spec$group]]
    child_path <- paste0(path, s, "_")
    in_disallowed <- s %in% disallowed
    has_direct <- s %in% names(direct_subs)
    routed <- routed_subs[[s]]

    if (in_disallowed) {
      if (has_direct || length(routed) > 0L) {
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

    # Inherit the child subgroup from parent `.base`, preserving explicit resets.
    child_base <- if (!is.null(base_obj$values[[s]])) base_obj$values[[s]] else NULL
    if (s %in% base_obj$reset && !has_direct) {
      reset_subs <- c(reset_subs, s)
    }

    # Direct subgroup arguments reset, overlay, or supply explicit child options.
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
        .validate_option_names(dval, paste0(path, s))
        direct_explicit <- dval
      } else {
        direct_explicit <- .coerce_subgroup_shorthand(dval, sub_spec$group, paste0(path, s))
        bad_sh <- intersect(names(direct_explicit), sub_spec$disallowed)
        bad_sh <- bad_sh[!vapply(direct_explicit[bad_sh], is.null, logical(1))]
        if (length(bad_sh) > 0L) {
          .abort_disallowed_shorthand(paste0(path, s), sub_spec$group, bad_sh[[1L]])
        }
      }
    }

    # Prefix-routed arguments override any matching key from a direct subgroup argument.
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
      is_root_tree = is_root_tree,
      track_diffs_only = track_diffs_only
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

# Validate names on a list of option arguments (`...` when `arg` is `NULL`, or
# a plain option list under `arg`): every element must have a non-blank, unique
# name that does not collide with `supplied` formals.
.validate_option_names <- function(x, arg = NULL, supplied = character(0)) {
  if (length(x) == 0L) {
    return(invisible(NULL))
  }
  nms <- names(x)
  if (is.null(nms) || any(is.na(nms) | .is_blank_string(nms))) {
    msg <- if (is.null(arg)) {
      "All option arguments in `...` must be named with non-blank names."
    } else {
      sprintf("`%s` must be a named list with non-blank names.", arg)
    }
    topictable_abort(msg, "options")
  }
  dup <- unique(c(nms[duplicated(nms)], intersect(nms, supplied)))
  if (length(dup) > 0L) {
    dup_str <- paste(encodeString(dup, quote = "\""), collapse = ", ")
    msg <- if (is.null(arg)) {
      sprintf("Duplicate option argument(s): %s.", dup_str)
    } else {
      sprintf("`%s` has duplicate option name(s): %s.", arg, dup_str)
    }
    topictable_abort(msg, "options")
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

# Coerce `.base` through the matching `as_topictable_options*` generic and
# unpack its values and tracking attributes.
.unpack_base <- function(base, group, spec) {
  if (is.null(base)) {
    return(list(values = list(), set = character(0), reset = character(0)))
  }
  base_obj <- .coerce_base(base, group)
  base_set <- attr(base_obj, "set")
  if (is.null(base_set)) {
    base_set <- character(0)
  }
  base_reset <- attr(base_obj, "reset")
  if (is.null(base_reset)) {
    base_reset <- character(0)
  }
  list(values = unclass(base_obj), set = base_set, reset = base_reset)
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

  base_dis <- attr(base_g, "disallowed")
  over_dis <- attr(over_g, "disallowed")
  combined_dis <- intersect(
    if (is.null(base_dis)) character(0) else base_dis,
    if (is.null(over_dis)) character(0) else over_dis
  )
  combined_dis <- combined_dis[vapply(out[combined_dis], is.null, logical(1))]

  structure(
    out,
    set = combined_set,
    group = group,
    reset = if (length(combined_reset) > 0L) combined_reset else NULL,
    disallowed = if (length(combined_dis) > 0L) combined_dis else NULL,
    class = unique(c(spec$class, "topictable_options_group"))
  )
}

# Coerce a scalar or named-vector shorthand passed directly to a subgroup slot
# into an explicit child list using the group's `shorthand` spec entry.
.coerce_subgroup_shorthand <- function(val, group, full_name) {
  spec <- .option_group_specs[[group]]
  sh <- spec$shorthand
  err_class <- unique(c(full_name, "options"))
  if (!is.null(sh)) {
    coerced <- sh$coerce(val, full_name)
    if (!is.null(coerced)) {
      return(coerced)
    }
    topictable_abort(
      sprintf("`%s` must be NULL, a `%s` object, a named list, or %s.", full_name, spec$class, sh$expected),
      err_class
    )
  }
  topictable_abort(
    sprintf("`%s` must be NULL, a `%s` object, or a named list.", full_name, spec$class),
    err_class
  )
}

# Find all flattened subgroup paths in the root options tree whose group
# matches `target_group` and allows `target_leaf`.
.find_allowed_slots <- function(target_group, target_leaf, group = "root",
                                path = character(0), disallowed = character(0)) {
  spec <- .option_group_specs[[group]]
  sub_names <- setdiff(.spec_names(spec$subgroups), disallowed)
  found <- character(0)
  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    full_path <- c(path, s)
    if (identical(sub_spec$group, target_group) && !(target_leaf %in% sub_spec$disallowed)) {
      found <- c(found, paste(full_path, collapse = "_"))
    }
    found <- c(
      found,
      .find_allowed_slots(
        target_group, target_leaf,
        group = sub_spec$group,
        path = full_path,
        disallowed = sub_spec$disallowed
      )
    )
  }
  found
}

# Abort with a `topictable_error_disallowed` error when a subgroup shorthand
# targets a disallowed leaf, naming the slots where that leaf is allowed.
.abort_disallowed_shorthand <- function(full_name, child_group, bad_leaf) {
  slots <- .find_allowed_slots(child_group, bad_leaf)
  slot_list <- paste(sprintf("`%s`", slots), collapse = ", ")
  if (identical(child_group, "align") && identical(bad_leaf, "horizontal") && length(slots) > 0L) {
    topictable_abort(
      sprintf(
        "`%s` does not accept a horizontal alignment shorthand (`%s_%s` is not allowed); use `align_numeric` / `align_other` for table-wide alignment, or set alignment on %s.",
        full_name, full_name, bad_leaf, slot_list
      ),
      c("disallowed", "options")
    )
  }
  if (length(slots) > 0L) {
    topictable_abort(
      sprintf(
        "`%s` does not accept a shorthand for `%s` (`%s_%s` is not allowed); set it on %s.",
        full_name, bad_leaf, full_name, bad_leaf, slot_list
      ),
      c("disallowed", "options")
    )
  }
  topictable_abort(
    sprintf("`%s_%s` is not allowed in this option group.", full_name, bad_leaf),
    c("disallowed", "options")
  )
}

# ==============================================================================
# Shared S3 coercion engine and namespace registration
# ==============================================================================

# Map the active S3 generic name (from `.Generic` in `env`) back to its
# `.option_group_specs` key.
.generic_to_group <- function(env) {
  if (!exists(".Generic", envir = env, inherits = FALSE)) {
    topictable_abort("Option coercion methods must be called via their S3 generic.", "options")
  }
  generic <- get(".Generic", envir = env, inherits = FALSE)
  coercers <- vapply(.option_group_specs, `[[`, character(1), "coercer")
  idx <- match(generic, coercers)
  if (is.na(idx)) {
    topictable_abort(sprintf("Unknown option coercion generic `%s`.", generic), "options")
  }
  names(.option_group_specs)[[idx]]
}

# Coerce a non-NULL `.base` argument through the matching `as_topictable_options*`
# generic so plain lists and pre-built objects follow the same validation path
# before mount-level exclusions are applied.
.coerce_base <- function(base, group) {
  if (is.null(base)) {
    return(NULL)
  }
  spec <- .option_group_specs[[group]]
  coercer <- get(spec$coercer, envir = topenv(environment()), inherits = FALSE)
  res <- coercer(base)
  if (!inherits(res, spec$class)) {
    topictable_abort(
      sprintf("`.base` must be NULL, a `%s` object, or a named list.", spec$class),
      "options"
    )
  }
  res
}

# Shared `NULL` coercion method body.
.as_options_null <- function(group, .base = NULL) {
  base_opts <- .coerce_base(.base, group)
  if (is.null(base_opts)) .resolve_group_top(group) else base_opts
}

# Shared plain-`list` coercion method body.
.as_options_list <- function(x, group, .base = NULL) {
  if (!.is_plain_list(x)) {
    return(.as_options_default(x, group, .base = .base))
  }
  base_opts <- .coerce_base(.base, group)
  .validate_option_names(x, "x")
  .resolve_group_top(group, explicit = x, base = base_opts, track_diffs_only = TRUE)
}

# Shared self-class coercion method body (re-validates `x`).
.as_options_self <- function(x, group, .base = NULL) {
  .coerce_base(.base, group)
  .revalidate_group_object(x, group)
}

# Shared `.default` coercion method body (handles plain lists defensively and
# aborts on unsupported types).
.as_options_default <- function(x, group, .base = NULL) {
  if (.is_plain_list(x)) {
    return(.as_options_list(x, group, .base = .base))
  }
  spec <- .option_group_specs[[group]]
  if (inherits(x, "topictable_options_group")) {
    if (identical(group, "root")) {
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
    topictable_abort(
      sprintf("`x` is a `%s` object, not a `%s` object.", class(x)[[1L]], spec$class),
      "options"
    )
  }
  topictable_abort(
    sprintf("`x` must be NULL, a `%s` object, or a named list.", spec$class),
    "options"
  )
}

# S3 method wrappers registered for the 13 subgroup coercion generics via `.onLoad()`.
.as_options_group_null <- function(x, ...) {
  .as_options_null(.generic_to_group(environment()))
}

.as_options_group_list <- function(x, ...) {
  .as_options_list(x, .generic_to_group(environment()))
}

.as_options_group_self <- function(x, ...) {
  .as_options_self(x, .generic_to_group(environment()))
}

.as_options_group_default <- function(x, ...) {
  .as_options_default(x, .generic_to_group(environment()))
}

# S3 method wrappers registered for the root `as_topictable_options()` generic.
.as_options_root_null <- function(x, .base = NULL, ...) {
  .as_options_null("root", .base = .base)
}

.as_options_root_list <- function(x, .base = NULL, ...) {
  .as_options_list(x, "root", .base = .base)
}

.as_options_root_self <- function(x, .base = NULL, ...) {
  .as_options_self(x, "root", .base = .base)
}

.as_options_root_default <- function(x, .base = NULL, ...) {
  .as_options_default(x, "root", .base = .base)
}

# Register S3 coercion methods for every option group in `.option_group_specs`.
.onLoad <- function(libname, pkgname) {
  ns <- asNamespace(pkgname)
  for (g in names(.option_group_specs)) {
    spec <- .option_group_specs[[g]]
    generic <- spec$coercer
    if (identical(g, "root")) {
      registerS3method(generic, "NULL", .as_options_root_null, envir = ns)
      registerS3method(generic, "list", .as_options_root_list, envir = ns)
      registerS3method(generic, spec$class, .as_options_root_self, envir = ns)
      registerS3method(generic, "default", .as_options_root_default, envir = ns)
    } else {
      registerS3method(generic, "NULL", .as_options_group_null, envir = ns)
      registerS3method(generic, "list", .as_options_group_list, envir = ns)
      registerS3method(generic, spec$class, .as_options_group_self, envir = ns)
      registerS3method(generic, "default", .as_options_group_default, envir = ns)
    }
  }
  invisible(NULL)
}

# Re-validate an existing `"topictable_options_group"` object of group `group`,
# catching post-construction mutations to leaves, subgroups, names, or
# disallowed child slots while preserving valid tracking metadata.
.revalidate_group_object <- function(x, group, path = "", disallowed = character(0)) {
  spec <- .option_group_specs[[group]]
  arg_label <- if (nzchar(path)) sub("_$", "", path) else "x"
  if (!inherits(x, spec$class) || !is.list(x)) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }
  obj_group <- attr(x, "group")
  if (!is.null(obj_group) && !identical(obj_group, group)) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }

  leaf_names <- .spec_names(spec$leaves)
  sub_names <- .spec_names(spec$subgroups)
  all_names <- c(leaf_names, sub_names)

  raw <- unclass(x)
  .validate_option_names(raw, arg_label)

  unknown <- setdiff(names(raw), all_names)
  if (length(unknown) > 0L) {
    topictable_abort(sprintf("Unknown option `%s%s`.", path, unknown[[1L]]), "options")
  }
  missing_fields <- setdiff(all_names, names(raw))
  if (length(missing_fields) > 0L) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }

  obj_disallowed <- attr(x, "disallowed")
  if (!is.null(obj_disallowed)) {
    obj_disallowed <- .validate_disallowed(obj_disallowed, all_names, group)
  } else {
    obj_disallowed <- character(0)
  }

  out <- list()
  for (lf in leaf_names) {
    full_name <- paste0(path, lf)
    raw_val <- raw[[lf]]
    if (lf %in% disallowed) {
      if (!.is_unset(raw_val)) {
        topictable_abort(
          sprintf("`%s` is not allowed in this option group.", full_name),
          c("disallowed", "options")
        )
      }
      out[lf] <- list(NULL)
    } else {
      out[lf] <- list(.run_leaf_validator(spec$leaves[[lf]], raw_val, full_name, leaf_class = lf))
    }
  }

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    child_spec <- .option_group_specs[[sub_spec$group]]
    child_path <- paste0(path, s, "_")
    raw_sub <- raw[[s]]
    if (s %in% disallowed) {
      if (!.is_unset(raw_sub)) {
        topictable_abort(
          sprintf("`%s%s` is not allowed in this option group.", path, s),
          c("disallowed", "options")
        )
      }
      out[s] <- list(NULL)
    } else if (is.null(raw_sub) && (s %in% obj_disallowed)) {
      out[s] <- list(NULL)
    } else if (inherits(raw_sub, child_spec$class)) {
      out[s] <- list(.revalidate_group_object(
        raw_sub,
        sub_spec$group,
        path = child_path,
        disallowed = sub_spec$disallowed
      ))
    } else {
      topictable_abort(
        sprintf("`%s%s` must be a `%s` object.", path, s, child_spec$class),
        c(paste0(path, s), "options")
      )
    }
  }

  attr_set <- attr(x, "set")
  if (is.null(attr_set)) {
    attr_set <- character(0)
  } else if (!is.character(attr_set) || anyNA(attr_set) || !all(attr_set %in% leaf_names)) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }

  attr_reset <- attr(x, "reset")
  if (!is.null(attr_reset) &&
      (!is.character(attr_reset) || anyNA(attr_reset) || !all(attr_reset %in% sub_names))) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }

  attr_slot_defaults <- attr(x, "slot_defaults")
  if (!is.null(attr_slot_defaults) && !is.list(attr_slot_defaults)) {
    topictable_abort(sprintf("`%s` is not a valid `%s` object.", arg_label, spec$class), "options")
  }

  attr_disallowed <- if (length(obj_disallowed) > 0L) obj_disallowed else NULL

  structure(
    out,
    set = attr_set,
    group = group,
    reset = attr_reset,
    slot_defaults = attr_slot_defaults,
    disallowed = attr_disallowed,
    class = unique(c(spec$class, "topictable_options_group"))
  )
}

# Recursively strip `"topictable_options_group"` classes into plain named
# lists. A leaf set to none is `NA` in the list, since `NULL` there would mean
# "not given" and rebuild with the default; a leaf that was never set stays
# `NULL`, so the list rebuilds the same `set` record.
.options_to_plain_list <- function(x) {
  if (!inherits(x, "topictable_options_group") || !is.list(x)) {
    return(x)
  }
  set_leaves <- attr(x, "set")
  nms <- names(x)
  out <- lapply(unclass(x), .options_to_plain_list)
  names(out) <- nms
  for (lf in intersect(set_leaves, nms[vapply(out, is.null, logical(1))])) {
    out[lf] <- list(NA)
  }
  out
}

# ==============================================================================
# Formatting helpers for `format()` and `print()`
# ==============================================================================

# Format a single leaf option value for compact printing.
.format_option_value <- function(val) {
  if (is.null(val)) {
    return("NA")
  }
  if (inherits(val, "topictable_color")) {
    return(.format_color_display(val, quote_hex = TRUE))
  }
  if (is.logical(val) && length(val) == 1L) {
    return(if (val) "TRUE" else "FALSE")
  }
  if (is.numeric(val) && length(val) == 1L) {
    return(.format_number(val))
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

# Count leaves in `x` that differ from `defaults` (or are marked in
# `set_fields` for a standalone all-NULL leaf group), ignoring disallowed slots.
.count_option_diffs <- function(x, defaults, group, disallowed, set_fields = character(0)) {
  spec <- .option_group_specs[[group]]
  leaf_names <- setdiff(.spec_names(spec$leaves), disallowed)
  sub_names <- setdiff(.spec_names(spec$subgroups), disallowed)

  n <- 0L
  for (lf in leaf_names) {
    if (!identical(x[[lf]], defaults[[lf]]) || (lf %in% set_fields)) {
      n <- n + 1L
    }
  }
  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    n <- n + .count_option_diffs(x[[s]], defaults[[s]], sub_spec$group, sub_spec$disallowed)
  }
  n
}

# Recursively format an option tree in one of two modes:
# - `"diff"`: only branches and leaves that differ from `defaults` (or are
#   marked in `set_fields` for a standalone all-NULL leaf group)
# - `"all"`: every allowed leaf and subgroup, prefixing modified/set leaves
#   with `*`
.format_option_tree <- function(x, defaults, group, disallowed, indent, mode,
                                show_default = TRUE, set_fields = character(0)) {
  spec <- .option_group_specs[[group]]
  leaf_names <- setdiff(.spec_names(spec$leaves), disallowed)
  sub_names <- setdiff(.spec_names(spec$subgroups), disallowed)
  lines <- character(0)

  for (lf in leaf_names) {
    val <- x[[lf]]
    def <- defaults[[lf]]
    changed <- !identical(val, def) || (lf %in% set_fields)
    if (identical(mode, "diff") && !changed) {
      next
    }
    val_str <- .format_option_value(val)
    def_suffix <- if (show_default && changed) {
      sprintf(" (default: %s)", .format_option_value(def))
    } else {
      ""
    }
    if (identical(mode, "diff")) {
      lines <- c(lines, sprintf("%s%s: %s%s", indent, lf, val_str, def_suffix))
    } else if (changed) {
      star_indent <- if (nchar(indent) >= 2L) paste0(substr(indent, 1L, nchar(indent) - 2L), "* ") else "* "
      lines <- c(lines, sprintf("%s%s: %s%s", star_indent, lf, val_str, def_suffix))
    } else {
      lines <- c(lines, sprintf("%s%s: %s", indent, lf, val_str))
    }
  }

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    sub_lines <- .format_option_tree(
      x[[s]], defaults[[s]], sub_spec$group, sub_spec$disallowed,
      indent = paste0(indent, "  "), mode = mode, show_default = show_default
    )
    if (length(sub_lines) > 0L) {
      lines <- c(lines, sprintf("%s%s:", indent, s), sub_lines)
    }
  }

  lines
}
