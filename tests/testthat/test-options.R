# ==============================================================================
# Top-level test helpers for enumerating gates and tree traversal
# ==============================================================================

.test_spec_names <- function(x) {
  nms <- names(x)
  if (is.null(nms)) character(0) else nms
}

# Independently count reachable leaf routes from `.option_group_specs` using
# an explicit stack (separate from `.test_collect_tree_facts()`).
.test_count_routes_from_specs <- function(specs) {
  stack <- list(list(group = "root", disallowed = character(0)))
  total <- 0L
  while (length(stack) > 0L) {
    node <- stack[[length(stack)]]
    stack <- stack[-length(stack)]
    spec <- specs[[node$group]]
    allowed_leaves <- setdiff(.test_spec_names(spec$leaves), node$disallowed)
    total <- total + length(allowed_leaves)
    allowed_subs <- setdiff(.test_spec_names(spec$subgroups), node$disallowed)
    for (s in allowed_subs) {
      sub_spec <- spec$subgroups[[s]]
      stack[[length(stack) + 1L]] <- list(
        group = sub_spec$group,
        disallowed = sub_spec$disallowed
      )
    }
  }
  total
}

.test_collect_tree_facts <- function(group = "root", path = character(0),
                                     disallowed = character(0),
                                     visited = character(0)) {
  specs <- topictable:::.option_group_specs
  spec <- specs[[group]]
  if (group %in% visited) {
    stop("Cycle detected in .option_group_specs at group: ", group)
  }
  visited <- c(visited, group)

  leaf_names <- .test_spec_names(spec$leaves)
  sub_names <- .test_spec_names(spec$subgroups)

  routes <- list()
  disallowed_slots <- list()

  for (lf in leaf_names) {
    full_path <- c(path, lf)
    key <- paste(full_path, collapse = "_")
    if (lf %in% disallowed) {
      disallowed_slots[[key]] <- list(
        key = key,
        path = full_path,
        parent_path = path,
        group = group,
        field = lf,
        is_subgroup = FALSE
      )
    } else {
      routes[[key]] <- list(
        key = key,
        path = full_path,
        group = group,
        leaf = lf,
        validator = spec$leaves[[lf]]
      )
    }
  }

  for (s in sub_names) {
    sub_spec <- spec$subgroups[[s]]
    full_path <- c(path, s)
    key <- paste(full_path, collapse = "_")
    if (s %in% disallowed) {
      disallowed_slots[[key]] <- list(
        key = key,
        path = full_path,
        parent_path = path,
        group = group,
        field = s,
        is_subgroup = TRUE,
        sub_group = sub_spec$group
      )
      next
    }
    child <- .test_collect_tree_facts(
      group = sub_spec$group,
      path = full_path,
      disallowed = sub_spec$disallowed,
      visited = visited
    )
    routes <- c(routes, child$routes)
    disallowed_slots <- c(disallowed_slots, child$disallowed_slots)
  }

  list(routes = routes, disallowed_slots = disallowed_slots)
}

.test_get_nested <- function(obj, path) {
  cur <- obj
  for (seg in path) {
    cur <- cur[[seg]]
  }
  cur
}

.test_set_nested <- function(obj, path, value) {
  if (length(path) == 1L) {
    obj[path] <- list(value)
    return(obj)
  }
  seg <- path[[1L]]
  obj[[seg]] <- .test_set_nested(obj[[seg]], path[-1L], value)
  obj
}

.test_build_nested_list <- function(path, value) {
  res <- value
  for (i in rev(seq_along(path))) {
    tmp <- list()
    tmp[path[[i]]] <- list(res)
    res <- tmp
  }
  res
}

.test_build_nested_constructors <- function(path, value, group = "root") {
  specs <- topictable:::.option_group_specs
  ns <- asNamespace("topictable")
  spec <- specs[[group]]
  ctor <- get(spec$constructor, envir = ns)
  arg <- path[[1L]]
  if (length(path) == 1L) {
    args <- list()
    args[arg] <- list(value)
    return(do.call(ctor, args))
  }
  sub_group <- spec$subgroups[[arg]]$group
  child_val <- .test_build_nested_constructors(path[-1L], value, group = sub_group)
  args <- list()
  args[arg] <- list(child_val)
  do.call(ctor, args)
}

.test_valid_case_for_validator <- function(validator) {
  switch(
    validator,
    pos_length = list(
      raw = 2.5,
      expected = "2.5pt",
      extra = list(
        list(raw = ".5pt", expected = "0.5pt"),
        list(raw = "1.5mm", expected = "1.5mm"),
        list(raw = "0.2cm", expected = "0.2cm"),
        list(raw = "1in", expected = "1in"),
        list(raw = "1.25em", expected = "1.25em"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list(0, -1, "0pt", "-1pt", "10px", "50%", "", "   ", NaN, Inf, TRUE, c(1, 2), "1pt); #panic()")
    ),
    nonneg_length = list(
      raw = 4,
      expected = "4pt",
      extra = list(
        list(raw = 0, expected = "0pt"),
        list(raw = "0pt", expected = "0pt"),
        list(raw = "0.5em", expected = "0.5em"),
        list(raw = ".25in", expected = "0.25in"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list(-0.5, "-1pt", "10px", "50%", "", "   ", NaN, Inf, TRUE, c(1, 2), "1pt); #panic()")
    ),
    color = list(
      raw = "steelblue",
      expected = topictable_color("steelblue"),
      extra = list(
        list(raw = "#1f2937", expected = topictable_color("#1f2937")),
        list(raw = "luma(50%)", expected = topictable_color("luma(50%)")),
        list(raw = "teal", expected = topictable_color("teal")),
        list(raw = topictable_color("red", alpha = 0.2), expected = topictable_color("red", alpha = 0.2)),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "not_a_color", "#12", 123, TRUE, NaN, c("red", "blue"), "#000000\"); #panic()")
    ),
    halign = list(
      raw = "center",
      expected = "center",
      extra = list(
        list(raw = "left", expected = "left"),
        list(raw = "right", expected = "right"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "justify", "top", 1, TRUE, NaN, c("left", "right"), "left); #panic()")
    ),
    valign = list(
      raw = "middle",
      expected = "middle",
      extra = list(
        list(raw = "top", expected = "top"),
        list(raw = "bottom", expected = "bottom"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "horizon", "left", 1, TRUE, NaN, c("top", "bottom"), "top); #panic()")
    ),
    rule_style = list(
      raw = "dashed",
      expected = "dashed",
      extra = list(
        list(raw = "solid", expected = "solid"),
        list(raw = "dotted", expected = "dotted"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "double", 1, TRUE, NaN, c("solid", "dashed"), "solid); #panic()")
    ),
    opt_flag = list(
      raw = TRUE,
      expected = TRUE,
      extra = list(
        list(raw = FALSE, expected = FALSE),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list(1, "TRUE", "", NaN, c(TRUE, FALSE), logical(0))
    ),
    flag = list(
      raw = FALSE,
      expected = FALSE,
      extra = list(
        list(raw = TRUE, expected = TRUE)
      ),
      invalid = list(NA, NaN, 1, "FALSE", "", c(TRUE, FALSE), logical(0))
    ),
    text = list(
      raw = " | ",
      expected = " | ",
      extra = list(
        list(raw = "custom", expected = "custom")
      ),
      invalid = list(NA, "", "   ", "\u00a0", 1, TRUE, c("a", "b"), character(0))
    ),
    opt_text = list(
      raw = "--",
      expected = "--",
      extra = list(
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "\u00a0", 1, TRUE, NaN, c("a", "b"), character(0))
    ),
    opt_text_trimmed = list(
      raw = " (cont.) ",
      expected = "(cont.)",
      extra = list(
        list(raw = "(cont.)", expected = "(cont.)"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", "\u00a0", 1, TRUE, NaN, c("a", "b"), character(0))
    ),
    font_face = list(
      raw = c("Inter", "Arial"),
      expected = c("Inter", "Arial"),
      extra = list(
        list(raw = "Arial", expected = "Arial"),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list("", "   ", c("Arial", ""), c("Arial", NA), "Arial\n", 1, TRUE, NaN, character(0))
    ),
    topic_layout = list(
      raw = "auto",
      expected = "auto",
      extra = list(
        list(raw = "column", expected = "column"),
        list(raw = "header", expected = "header"),
        list(raw = c("header", "column"), expected = c("header", "column")),
        list(raw = c(Subject = "column", Part = "header"), expected = c(Subject = "column", Part = "header"))
      ),
      invalid = list(
        NA, "", "bogus", character(0), 1, TRUE,
        c("auto", "column"),
        c("column", "header"),
        c(Part = "header", "column"),
        c(Part = "header", Part = "column")
      )
    ),
    unit_interval = list(
      raw = 0.75,
      expected = 0.75,
      extra = list(
        list(raw = 0, expected = 0),
        list(raw = 1, expected = 1),
        list(raw = 0L, expected = 0),
        list(raw = 1L, expected = 1)
      ),
      invalid = list(NA, NaN, -0.01, 1.01, Inf, "0.5", TRUE, c(0.2, 0.5))
    ),
    page_orientation = list(
      raw = "landscape",
      expected = "landscape",
      extra = list(
        list(raw = "auto", expected = "auto"),
        list(raw = "portrait", expected = "portrait")
      ),
      invalid = list(NA, "", "   ", "wide", 1, TRUE, c("auto", "portrait"), "auto); #panic()")
    ),
    pos_number = list(
      raw = 1.5,
      expected = 1.5,
      extra = list(
        list(raw = 2L, expected = 2),
        list(raw = NA, expected = NULL),
        list(raw = NA, expected = NULL)
      ),
      invalid = list(0, -1, NaN, Inf, -Inf, "1.5", TRUE, c(1, 2), numeric(0))
    ),
    caption_position = list(
      raw = "bottom",
      expected = "bottom",
      extra = list(
        list(raw = "top", expected = "top")
      ),
      invalid = list(NA, "", "   ", "left", 1, TRUE, c("top", "bottom"), "top); #panic()")
    ),
    stop("Unhandled validator in test table: ", validator)
  )
}

# Pick an override guaranteed to differ from `default_val` for route testing.
.test_route_override <- function(validator, default_val) {
  spec <- .test_valid_case_for_validator(validator)
  bad <- spec$invalid[[1L]]
  for (cand in spec$invalid) {
    if (!topictable:::.is_unset(cand)) {
      bad <- cand
      break
    }
  }
  if (!identical(spec$expected, default_val)) {
    return(list(raw = spec$raw, expected = spec$expected, bad = bad))
  }
  for (alt in spec$extra) {
    if (!identical(alt$expected, default_val)) {
      return(list(raw = alt$raw, expected = alt$expected, bad = bad))
    }
  }
  stop("No distinct override found for validator: ", validator)
}

# Find the first allowed leaf reachable from `group` (respecting `disallowed`),
# returning its path, leaf name, validator key, and effective default.
.test_first_allowed_leaf <- function(group, disallowed = character(0),
                                     slot_defaults = list()) {
  specs <- topictable:::.option_group_specs
  spec <- specs[[group]]
  for (lf in setdiff(.test_spec_names(spec$leaves), disallowed)) {
    def_val <- if (lf %in% names(slot_defaults)) slot_defaults[[lf]] else spec$defaults[[lf]]
    return(list(
      path = lf,
      leaf = lf,
      validator = spec$leaves[[lf]],
      default = def_val
    ))
  }
  for (s in setdiff(.test_spec_names(spec$subgroups), disallowed)) {
    sub_spec <- spec$subgroups[[s]]
    child_defaults <- sub_spec$defaults
    if (s %in% names(slot_defaults) && is.list(slot_defaults[[s]])) {
      child_defaults <- topictable:::.merge_slot_defaults(child_defaults, slot_defaults[[s]])
    }
    found <- .test_first_allowed_leaf(sub_spec$group, sub_spec$disallowed, child_defaults)
    if (!is.null(found)) {
      found$path <- c(s, found$path)
      return(found)
    }
  }
  NULL
}

# Build valid (nested and flattened) and invalid test lists targeting a direct
# leaf or subgroup field `fld` of `group`.
.test_field_case <- function(group, fld) {
  specs <- topictable:::.option_group_specs
  spec <- specs[[group]]
  if (fld %in% .test_spec_names(spec$leaves)) {
    vname <- spec$leaves[[fld]]
    ov <- .test_route_override(vname, spec$defaults[[fld]])
    return(list(
      path = fld,
      leaf = fld,
      raw = ov$raw,
      expected = ov$expected,
      bad = ov$bad,
      valid_nested = stats::setNames(list(ov$raw), fld),
      valid_flat = stats::setNames(list(ov$raw), fld),
      bad_nested = stats::setNames(list(ov$bad), fld),
      bad_flat = stats::setNames(list(ov$bad), fld)
    ))
  }
  sub_spec <- spec$subgroups[[fld]]
  info <- .test_first_allowed_leaf(sub_spec$group, sub_spec$disallowed, sub_spec$defaults)
  ov <- .test_route_override(info$validator, info$default)
  full_path <- c(fld, info$path)
  flat_key <- paste(full_path, collapse = "_")
  list(
    path = full_path,
    leaf = info$leaf,
    raw = ov$raw,
    expected = ov$expected,
    bad = ov$bad,
    valid_nested = .test_build_nested_list(full_path, ov$raw),
    valid_flat = stats::setNames(list(ov$raw), flat_key),
    bad_nested = .test_build_nested_list(full_path, ov$bad),
    bad_flat = stats::setNames(list(ov$bad), flat_key)
  )
}

# Expected standalone defaults for all 42 distinct (group, leaf) pairs.
.test_leaf_defaults <- list(
  "rule.show" = NULL,
  "rule.width" = NULL,
  "rule.color" = NULL,
  "rule.style" = NULL,
  "font.face" = NULL,
  "font.size" = NULL,
  "font.color" = NULL,
  "font.bold" = NULL,
  "font.italic" = NULL,
  "fill.color" = NULL,
  "fill.stripe" = NULL,
  "align.numeric" = NULL,
  "align.other" = NULL,
  "align.horizontal" = NULL,
  "align.vertical" = NULL,
  "inset.all" = NULL,
  "inset.x" = NULL,
  "inset.y" = NULL,
  "inset.top" = NULL,
  "inset.bottom" = NULL,
  "inset.left" = NULL,
  "inset.right" = NULL,
  "gutter.column" = NULL,
  "gutter.row" = NULL,
  "header.repeating" = TRUE,
  "heading.repeating" = TRUE,
  "heading.sep" = ", ",
  "topic.layout" = "column",
  "topic.labels" = FALSE,
  "topic.label_sep" = ": ",
  "topic.continued" = "(continued)",
  "topic.missing_text" = "(missing)",
  "topic.blank_text" = "(blank)",
  "topic.keep_groups" = TRUE,
  "topic.keep_groups_min_fill" = 0.5,
  "page.orientation" = "auto",
  "page.limit" = NULL,
  "figure.breakable" = TRUE,
  "figure.caption_sticky" = TRUE,
  "figure.caption_position" = "top",
  "root.na_text" = NULL,
  "root.minus_sign" = TRUE
)

# Expected root defaults for all 102 reachable flattened routes.
.test_route_defaults <- list(
  na_text = NULL,
  minus_sign = TRUE,
  rule_width = NULL,
  rule_color = NULL,
  rule_style = "solid",
  frame_top_show = TRUE,
  frame_top_width = NULL,
  frame_top_color = NULL,
  frame_top_style = NULL,
  frame_bottom_show = TRUE,
  frame_bottom_width = NULL,
  frame_bottom_color = NULL,
  frame_bottom_style = NULL,
  grid_show = FALSE,
  grid_width = NULL,
  grid_color = NULL,
  grid_style = NULL,
  font_face = NULL,
  font_size = NULL,
  font_color = NULL,
  font_bold = NULL,
  font_italic = NULL,
  fill_color = NULL,
  fill_stripe = NULL,
  align_numeric = "right",
  align_other = "left",
  align_vertical = NULL,
  inset_all = NULL,
  inset_x = NULL,
  inset_y = NULL,
  inset_top = NULL,
  inset_bottom = NULL,
  inset_left = NULL,
  inset_right = NULL,
  gutter_column = NULL,
  gutter_row = NULL,
  header_repeating = TRUE,
  header_font_face = NULL,
  header_font_size = NULL,
  header_font_color = NULL,
  header_font_bold = TRUE,
  header_font_italic = NULL,
  header_fill_color = NULL,
  header_align_horizontal = NULL,
  header_align_vertical = NULL,
  header_inset_all = NULL,
  header_inset_x = NULL,
  header_inset_y = NULL,
  header_inset_top = NULL,
  header_inset_bottom = NULL,
  header_inset_left = NULL,
  header_inset_right = NULL,
  header_rule_show = TRUE,
  header_rule_width = NULL,
  header_rule_color = NULL,
  header_rule_style = NULL,
  header_column_rule_show = TRUE,
  header_column_rule_width = NULL,
  header_column_rule_color = NULL,
  header_column_rule_style = NULL,
  header_column_font_face = NULL,
  header_column_font_size = NULL,
  header_column_font_color = NULL,
  header_column_font_bold = NULL,
  header_column_font_italic = NULL,
  header_column_fill_color = NULL,
  header_column_align_horizontal = NULL,
  header_column_align_vertical = NULL,
  topic_layout = "column",
  topic_labels = FALSE,
  topic_label_sep = ": ",
  topic_continued = "(continued)",
  topic_missing_text = "(missing)",
  topic_blank_text = "(blank)",
  topic_keep_groups = TRUE,
  topic_keep_groups_min_fill = 0.5,
  topic_rule_show = FALSE,
  topic_rule_width = NULL,
  topic_rule_color = NULL,
  topic_rule_style = NULL,
  topic_column_font_face = NULL,
  topic_column_font_size = NULL,
  topic_column_font_color = NULL,
  topic_column_font_bold = FALSE,
  topic_column_font_italic = NULL,
  topic_column_fill_color = NULL,
  topic_column_align_horizontal = "left",
  topic_column_align_vertical = NULL,
  topic_heading_repeating = TRUE,
  topic_heading_sep = ", ",
  topic_heading_font_face = NULL,
  topic_heading_font_size = NULL,
  topic_heading_font_color = NULL,
  topic_heading_font_bold = TRUE,
  topic_heading_font_italic = NULL,
  topic_heading_fill_color = NULL,
  topic_heading_align_horizontal = "left",
  page_orientation = "auto",
  page_limit = NULL,
  figure_breakable = TRUE,
  figure_caption_sticky = TRUE,
  figure_caption_position = "top"
)

# Expected disallowed slots reachable from root (16 entries).
.test_disallowed_values <- list(
  rule_show = TRUE,
  align_horizontal = "center",
  header_fill_stripe = "grey95",
  header_align_numeric = "right",
  header_align_other = "left",
  header_column_fill_stripe = "grey95",
  header_column_align_numeric = "right",
  header_column_align_other = "left",
  topic_column_rule = topictable_options_rule(show = TRUE, width = 1),
  topic_column_fill_stripe = "grey95",
  topic_column_align_numeric = "right",
  topic_column_align_other = "left",
  topic_heading_fill_stripe = "grey95",
  topic_heading_align_numeric = "right",
  topic_heading_align_other = "left",
  topic_heading_align_vertical = "middle"
)

# ==============================================================================
# Gate 1-3: Structural invariants & 100% test-table completeness
# ==============================================================================

test_that("registry matches exported constructor formals for every group", {
  specs <- topictable:::.option_group_specs
  ns <- asNamespace("topictable")

  for (g in names(specs)) {
    spec <- specs[[g]]
    fn <- get(spec$constructor, envir = ns)
    expected_formals <- c(
      "...",
      .test_spec_names(spec$leaves),
      .test_spec_names(spec$subgroups),
      ".base", ".disallowed"
    )
    expect_identical(names(formals(fn)), expected_formals, info = g)
  }
})

test_that("option group tree is acyclic and satisfies prefix-unambiguity invariants", {
  specs <- topictable:::.option_group_specs
  facts <- .test_collect_tree_facts()
  expect_identical(length(facts$routes), .test_count_routes_from_specs(specs))

  for (g in names(specs)) {
    spec <- specs[[g]]
    leaves <- .test_spec_names(spec$leaves)
    subs <- .test_spec_names(spec$subgroups)

    expect_length(intersect(leaves, subs), 0L)
    expect_false(any(grepl("_", subs, fixed = TRUE)), info = g)
    for (s in subs) {
      expect_false(any(startsWith(leaves, paste0(s, "_"))), info = paste(g, s))
    }
  }
})

test_that("enumerating test tables cover 100% of leaves, routes, and disallowed slots", {
  specs <- topictable:::.option_group_specs
  all_leaves <- character(0)
  for (g in names(specs)) {
    lf <- .test_spec_names(specs[[g]]$leaves)
    if (length(lf) > 0L) {
      all_leaves <- c(all_leaves, paste0(g, ".", lf))
    }
  }

  facts <- .test_collect_tree_facts()
  expected_n_routes <- .test_count_routes_from_specs(specs)

  expect_identical(length(facts$routes), expected_n_routes)
  expect_identical(length(.test_route_defaults), expected_n_routes)
  expect_setequal(names(.test_leaf_defaults), all_leaves)
  expect_setequal(names(.test_route_defaults), names(facts$routes))
  expect_setequal(names(.test_disallowed_values), names(facts$disallowed_slots))
})

# ==============================================================================
# Enumerating loop 1: Every leaf validator in its owning group
# ==============================================================================

test_that("every leaf option validates defaults, valid overrides, and classed errors", {
  specs <- topictable:::.option_group_specs
  ns <- asNamespace("topictable")

  for (g in names(specs)) {
    spec <- specs[[g]]
    ctor <- get(spec$constructor, envir = ns)
    def_obj <- ctor()

    for (lf in .test_spec_names(spec$leaves)) {
      key <- paste0(g, ".", lf)
      vname <- spec$leaves[[lf]]
      vspec <- .test_valid_case_for_validator(vname)

      # Standalone default.
      expect_identical(def_obj[[lf]], .test_leaf_defaults[[key]], info = key)

      # An explicit NULL is an option not given: the default, standalone and
      # on top of a base that sets the leaf.
      null_args <- list()
      null_args[lf] <- list(NULL)
      expect_identical(do.call(ctor, null_args), def_obj, info = key)
      set_args <- list()
      set_args[lf] <- list(vspec$raw)
      set_obj <- do.call(ctor, set_args)
      expect_identical(do.call(ctor, c(list(.base = set_obj), null_args)), set_obj, info = key)

      # Valid primary and extra values.
      cases <- c(list(list(raw = vspec$raw, expected = vspec$expected)), vspec$extra)
      for (cs in cases) {
        args <- list()
        args[lf] <- list(cs$raw)
        res <- do.call(ctor, args)
        expect_identical(res[[lf]], cs$expected, info = key)
      }

      # Invalid values trigger leaf-specific, options, and topictable error classes.
      for (bad in vspec$invalid) {
        args <- list()
        args[lf] <- list(bad)
        err <- expect_error(do.call(ctor, args), class = paste0("topictable_error_", lf))
        expect_s3_class(err, "topictable_error_options")
        expect_s3_class(err, "topictable_error")
        if (identical(vname, "color")) {
          expect_s3_class(err, "topictable_error_color")
        }
      }
    }
  }
})

# ==============================================================================
# Enumerating loop 2: Every reachable flattened route from root
# ==============================================================================

test_that("every flattened route matches defaults, 4 equivalent forms, .base/update isolation, and error routing", {
  facts <- .test_collect_tree_facts()
  def_root <- topictable_options()

  # Non-default base used to verify single-leaf isolation for .base and update().
  base_opts <- topictable_options(
    na_text = "--",
    minus_sign = FALSE,
    font_face = "Inter",
    header_column_rule_width = 1.25,
    topic_rule = TRUE,
    topic_keep_groups_min_fill = 0.25,
    page_orientation = "landscape"
  )

  old_opt <- options(topictable.options = NULL)
  on.exit(options(old_opt), add = TRUE)

  for (r in facts$routes) {
    route <- r$key
    expected_def <- .test_route_defaults[[route]]

    # 1. Default check in topictable_options().
    expect_identical(.test_get_nested(def_root, r$path), expected_def, info = route)

    # 2. Equivalence across all 4 construction forms.
    ov <- .test_route_override(r$validator, expected_def)
    flat_args <- list()
    flat_args[route] <- list(ov$raw)

    obj_flat <- do.call(topictable_options, flat_args)
    obj_nested <- .test_build_nested_constructors(r$path, ov$raw)
    obj_list_flat <- as_topictable_options(flat_args)
    obj_list_nested <- as_topictable_options(.test_build_nested_list(r$path, ov$raw))

    expect_identical(.test_get_nested(obj_flat, r$path), ov$expected, info = route)
    expect_identical(obj_nested, obj_flat, info = paste("nested ctor:", route))
    expect_identical(obj_list_flat, obj_flat, info = paste("flat list:", route))
    expect_identical(obj_list_nested, obj_flat, info = paste("nested list:", route))

    # 3. `.base` and `update()` isolation: only `route` changes.
    base_val <- .test_get_nested(base_opts, r$path)
    ov_base <- .test_route_override(r$validator, base_val)
    upd_args <- list()
    upd_args[route] <- list(ov_base$raw)

    via_base <- do.call(topictable_options, c(list(.base = base_opts), upd_args))
    via_update <- do.call(update, c(list(object = base_opts), upd_args))
    expect_identical(via_base, via_update, info = paste("base vs update:", route))
    expect_identical(.test_get_nested(via_base, r$path), ov_base$expected, info = paste("updated leaf:", route))

    # Restoring the single changed leaf to base_val yields base_opts identically
    # after round-tripping through plain list.
    restored <- .test_set_nested(as.list(via_base), r$path, base_val)
    expect_identical(as_topictable_options(restored), base_opts, info = paste("isolation:", route))

    # 4. Invalid value reaches the same leaf validator via all 4 arrival paths.
    bad_args <- list()
    bad_args[route] <- list(ov$bad)

    err_direct <- expect_error(
      do.call(topictable_options, bad_args),
      class = paste0("topictable_error_", route)
    )
    expect_s3_class(err_direct, paste0("topictable_error_", r$leaf))
    expect_s3_class(err_direct, "topictable_error_options")
    expect_true(grepl(route, conditionMessage(err_direct), fixed = TRUE), info = route)

    err_list <- expect_error(
      as_topictable_options(bad_args),
      class = paste0("topictable_error_", route)
    )
    expect_s3_class(err_list, paste0("topictable_error_", r$leaf))

    options(topictable.options = bad_args)
    err_session <- expect_error(
      topictable:::.resolve_table_options(),
      class = paste0("topictable_error_", route)
    )
    expect_s3_class(err_session, paste0("topictable_error_", r$leaf))
    options(topictable.options = NULL)

    mut <- .test_set_nested(def_root, r$path, ov$bad)
    err_mut <- expect_error(
      as_topictable_options(mut),
      class = paste0("topictable_error_", route)
    )
    expect_s3_class(err_mut, paste0("topictable_error_", r$leaf))
  }
})

# ==============================================================================
# Enumerating loop 3: Every .disallowed slot in every way it can arrive
# ==============================================================================

test_that("every disallowed slot errors when explicit and is ignored through .base or pre-built group", {
  facts <- .test_collect_tree_facts()
  specs <- topictable:::.option_group_specs
  ns <- asNamespace("topictable")
  def_root <- topictable_options()

  for (d in facts$disallowed_slots) {
    key <- d$key
    val <- .test_disallowed_values[[key]]
    ctor <- get(specs[[d$group]]$constructor, envir = ns)

    # 1. Explicit non-NULL flattened call -> topictable_error_disallowed.
    flat_args <- list()
    flat_args[key] <- list(val)
    err_flat <- expect_error(do.call(topictable_options, flat_args), class = "topictable_error_disallowed")
    expect_s3_class(err_flat, "topictable_error_options")

    # 2. Explicit non-NULL nested plain list -> topictable_error_disallowed.
    nested_list <- .test_build_nested_list(d$path, val)
    expect_error(as_topictable_options(nested_list), class = "topictable_error_disallowed")

    # 3. Direct call to owning group with .disallowed -> topictable_error_disallowed.
    direct_args <- list(.disallowed = d$field)
    direct_args[d$field] <- list(val)
    expect_error(do.call(ctor, direct_args), class = "topictable_error_disallowed")

    # 4. Explicit NULL is an option not given, so it is allowed; NA is a
    # value (none) and is refused like any other.
    null_args <- list()
    null_args[key] <- list(NULL)
    res_null <- do.call(topictable_options, null_args)
    expect_null(.test_get_nested(res_null, d$path))
    expect_identical(res_null, def_root, info = paste("NULL disallowed:", key))

    na_args <- list()
    na_args[key] <- list(NA)
    expect_error(do.call(topictable_options, na_args), class = "topictable_error_disallowed")

    # 5. Pre-built group object with disallowed field set: ignored via .base.
    prebuilt_args <- list()
    prebuilt_args[d$field] <- list(val)
    prebuilt <- do.call(ctor, prebuilt_args)
    via_base <- ctor(.base = prebuilt, .disallowed = d$field)
    expect_null(via_base[[d$field]])

    # 6. Pre-built group object mounted into parent slot: ignored cleanly.
    mounted_args <- list()
    mounted_args[paste(d$parent_path, collapse = "_")] <- list(prebuilt)
    res_mounted <- do.call(topictable_options, mounted_args)
    expect_null(.test_get_nested(res_mounted, d$path))

    # 7. Pre-built group via .base PLUS explicit non-NULL -> error.
    both_args <- list(.base = prebuilt, .disallowed = d$field)
    both_args[d$field] <- list(val)
    expect_error(do.call(ctor, both_args), class = "topictable_error_disallowed")
  }

  # Disallowed subgroup leaf routes (`topic_column_rule_*`) also error for any
  # value, NA included, and are ignored when NULL (not given).
  expect_error(topictable_options(topic_column_rule_width = 1), class = "topictable_error_disallowed")
  expect_error(topictable_options(topic_column_rule_show = TRUE), class = "topictable_error_disallowed")
  expect_error(topictable_options(topic_column_rule_show = NA), class = "topictable_error_disallowed")
  expect_null(topictable_options(topic_column_rule_width = NULL)$topic$column$rule)
})

# ==============================================================================
# Precedence (outermost wins), shorthands, and .base at every level
# ==============================================================================

test_that("outermost-wins precedence holds at every nesting depth", {
  # 4-level collision on header_column_rule_width.
  r_obj <- topictable_options_rule(width = 0.25, color = "grey60")
  c_obj <- topictable_options_column(rule = r_obj, rule_width = 0.5)
  expect_identical(c_obj$rule$width, "0.5pt")
  expect_identical(c_obj$rule$color, topictable_color("grey60"))

  h_obj <- topictable_options_header(column = c_obj, column_rule_width = 0.75)
  expect_identical(h_obj$column$rule$width, "0.75pt")
  expect_identical(h_obj$column$rule$color, topictable_color("grey60"))

  root_obj <- topictable_options(header = h_obj, header_column_rule_width = 1)
  expect_identical(root_obj$header$column$rule$width, "1pt")
  expect_identical(root_obj$header$column$rule$color, topictable_color("grey60"))

  # Outer explicit NULL is not given and keeps the inner leaf.
  expect_identical(
    topictable_options(header = h_obj, header_column_rule_width = NULL),
    topictable_options(header = h_obj)
  )

  # Outer explicit NA clears inner leaf.
  cleared_leaf <- topictable_options(header = h_obj, header_column_rule_width = NA)
  expect_null(cleared_leaf$header$column$rule$width)
  expect_identical(cleared_leaf$header$column$rule$color, topictable_color("grey60"))

  # Outer explicit NA resets inner subgroup to slot defaults; NULL keeps it.
  expect_identical(topictable_options(header = h_obj, header_column = NULL), topictable_options(header = h_obj))
  reset_col <- topictable_options(header = h_obj, header_column = NA)
  expect_null(reset_col$header$column$rule$width)
  expect_null(reset_col$header$column$rule$color)
  expect_true(reset_col$header$column$rule$show)

  reset_header <- topictable_options(.base = root_obj, header = NA)
  expect_identical(reset_header, topictable_options())

  # Mixed nested and flattened in as_topictable_options(): flattened (outer) wins.
  mixed <- as_topictable_options(list(
    header = list(column = list(rule = list(width = 0.5, color = "red"))),
    header_column_rule_width = 1.5
  ))
  expect_identical(mixed$header$column$rule$width, "1.5pt")
  expect_identical(mixed$header$column$rule$color, topictable_color("red"))
})

test_that("reused pre-built subgroups preserve slot defaults unless explicitly set", {
  brand_font <- topictable_options_font(face = "Arial", size = 9)
  h <- topictable_options_header(font = brand_font)
  expect_identical(h$font$face, "Arial")
  expect_identical(h$font$size, "9pt")
  expect_true(h$font$bold)

  # Explicitly setting bold = FALSE or bold = NA overrides slot default.
  h_regular <- topictable_options_header(font = topictable_options_font(face = "Arial", bold = FALSE))
  expect_false(h_regular$font$bold)

  h_inherit <- topictable_options_header(font = topictable_options_font(face = "Arial", bold = NA))
  expect_null(h_inherit$font$bold)

  # Pre-built fill with stripe reuses cleanly in header while dropping stripe.
  house_fill <- topictable_options_fill(color = "white", stripe = "grey95")
  opts <- topictable_options(fill = house_fill, header_fill = house_fill)
  expect_identical(opts$fill$color, topictable_color("white"))
  expect_identical(opts$fill$stripe, topictable_color("grey95"))
  expect_identical(opts$header$fill$color, topictable_color("white"))
  expect_null(opts$header$fill$stripe)
})

test_that("scalar and named-vector shorthands coerce cleanly and enforce disallowed", {
  opts <- topictable_options(
    frame_top = FALSE,
    frame_bottom = TRUE,
    grid = TRUE,
    topic_rule = TRUE,
    topic_rule_width = 0.25,
    header_fill = "grey95",
    header_align = "center",
    inset = 4,
    header_inset = c(x = 6, y = 3)
  )
  expect_false(opts$frame$top$show)
  expect_true(opts$frame$bottom$show)
  expect_true(opts$grid$show)
  expect_true(opts$topic$rule$show)
  expect_identical(opts$topic$rule$width, "0.25pt")
  expect_identical(opts$header$fill$color, topictable_color("grey95"))
  expect_identical(opts$header$align$horizontal, "center")
  expect_identical(opts$inset$all, "4pt")
  expect_identical(opts$header$inset$x, "6pt")
  expect_identical(opts$header$inset$y, "3pt")

  # Shorthand + explicit leaf override on same leaf: flattened leaf wins.
  over <- topictable_options(topic_rule = TRUE, topic_rule_show = FALSE)
  expect_false(over$topic$rule$show)

  # topictable_color object works as fill shorthand.
  c_fill <- topictable_color("steelblue", alpha = 0.1)
  expect_identical(topictable_options(header_fill = c_fill)$header$fill$color, c_fill)

  # String length works as inset shorthand.
  expect_identical(topictable_options(inset = "0.5em")$inset$all, "0.5em")

  # Disallowed shorthands error with topictable_error_disallowed and name where
  # those options can be set.
  err_rule <- expect_error(topictable_options(rule = TRUE), class = "topictable_error_disallowed")
  expect_true(grepl("frame_top", conditionMessage(err_rule), fixed = TRUE))
  expect_true(grepl("topic_rule", conditionMessage(err_rule), fixed = TRUE))

  err_align <- expect_error(topictable_options(align = "center"), class = "topictable_error_disallowed")
  expect_true(grepl("align_numeric", conditionMessage(err_align), fixed = TRUE))
  expect_true(grepl("align_other", conditionMessage(err_align), fixed = TRUE))
  expect_true(grepl("header_align", conditionMessage(err_align), fixed = TRUE))
  expect_true(grepl("header_column_align", conditionMessage(err_align), fixed = TRUE))
  expect_true(grepl("topic_column_align", conditionMessage(err_align), fixed = TRUE))
  expect_true(grepl("topic_heading_align", conditionMessage(err_align), fixed = TRUE))

  # Invalid shorthand types error with topictable_error_options.
  expect_error(topictable_options(topic_rule = 5), class = "topictable_error_options")
  expect_error(topictable_options(header_fill = 5), class = "topictable_error_options")
  expect_error(topictable_options(header_align = 5), class = "topictable_error_options")
  expect_error(topictable_options(inset = TRUE), class = "topictable_error_options")
  expect_error(topictable_options(inset = c(1, 2)), class = "topictable_error_options")
  expect_error(topictable_options(font = "Arial"), class = "topictable_error_options")
})

test_that(".base and update() work at leaf, section, and root levels", {
  # Leaf group .base and update().
  f1 <- topictable_options_font(face = "Arial", size = 9)
  f2 <- topictable_options_font(.base = f1, size = 11, italic = TRUE)
  expect_identical(f2$face, "Arial")
  expect_identical(f2$size, "11pt")
  expect_true(f2$italic)
  expect_identical(update(f1, size = 11, italic = TRUE), f2)

  # Plain list .base goes through the matching `as_topictable_options*()`
  # coercer first, so it behaves identically to an object .base: mount-level
  # disallowed fields on the target constructor are dropped silently after
  # validation, invalid values error before exclusion, and explicit disallowed
  # arguments or unknown names error.
  from_list_font <- topictable_options_font(.disallowed = "face", .base = list(face = "x"))
  expect_null(from_list_font$face)
  expect_identical(
    from_list_font,
    topictable_options_font(.disallowed = "face", .base = as_topictable_options_font(list(face = "x")))
  )

  from_list_fill <- topictable_options_fill(
    .base = list(stripe = "grey95", color = "white"),
    .disallowed = "stripe"
  )
  expect_null(from_list_fill$stripe)
  expect_identical(from_list_fill$color, topictable_color("white"))
  expect_identical(
    from_list_fill,
    topictable_options_fill(
      .base = as_topictable_options_fill(list(stripe = "grey95", color = "white")),
      .disallowed = "stripe"
    )
  )

  # A pre-built subgroup object inside a root list .base drops its
  # mount-disallowed field cleanly, whereas a plain list with a field
  # disallowed at the root mount errors identically to as_topictable_options().
  from_list_rule_obj <- topictable_options(
    .base = list(rule = as_topictable_options_rule(list(show = TRUE, width = 1)))
  )
  expect_null(from_list_rule_obj$rule$show)
  expect_identical(from_list_rule_obj$rule$width, "1pt")

  expect_error(
    topictable_options(.base = list(rule = list(show = TRUE))),
    class = "topictable_error_disallowed"
  )
  expect_error(
    as_topictable_options(NULL, .base = list(rule = list(show = TRUE))),
    class = "topictable_error_disallowed"
  )

  # Invalid values in a list .base error even when disallowed at the mount.
  expect_error(
    topictable_options_font(.disallowed = "face", .base = list(face = 123)),
    class = "topictable_error_face"
  )
  expect_error(
    topictable_options_fill(.disallowed = "stripe", .base = list(stripe = "not_a_color", color = "white")),
    class = "topictable_error_stripe"
  )

  expect_error(
    topictable_options_font(.disallowed = "face", .base = list(face = "x"), face = "y"),
    class = "topictable_error_disallowed"
  )
  expect_error(
    topictable_options(.disallowed = "na_text", .base = list(na_text = "--"), na_text = "--"),
    class = "topictable_error_disallowed"
  )
  expect_error(
    topictable_options(.base = list(bogus = 1)),
    class = "topictable_error_options"
  )
  expect_error(
    topictable_options(.base = list(rule = list(bogus = 1))),
    class = "topictable_error_options"
  )
  expect_error(
    topictable_options_font(.disallowed = "face", .base = list(bogus = 1)),
    class = "topictable_error_options"
  )

  # Plain list .base overridden cleanly by explicit args (nested and flattened).
  o_list_base <- topictable_options(
    .base = list(header_font_face = "Times", header_font_size = 10),
    header = list(font = list(face = "Arial"))
  )
  expect_identical(o_list_base$header$font$face, "Arial")
  expect_identical(o_list_base$header$font$size, "10pt")

  # NA leaf clears that leaf; NA group resets to slot defaults; NULL changes
  # nothing; explicit default restores a single leaf without resetting
  # sibling leaves.
  hf_base <- topictable_options(header_font_face = "Arial", header_font_bold = FALSE)
  expect_identical(update(hf_base, header_font_bold = NULL, header_font = NULL), hf_base)
  hf_cleared <- update(hf_base, header_font_bold = NA)
  expect_null(hf_cleared$header$font$bold)
  expect_identical(hf_cleared$header$font$face, "Arial")

  hf_reset <- update(hf_base, header_font = NA)
  expect_true(hf_reset$header$font$bold)
  expect_null(hf_reset$header$font$face)

  hf_restored <- update(hf_base, header_font_bold = TRUE)
  expect_true(hf_restored$header$font$bold)
  expect_identical(hf_restored$header$font$face, "Arial")

  # Section group .base and update() preserve slot defaults and disallowed rules.
  h1 <- topictable_options_header(font_face = "Arial")
  h2 <- update(h1, fill = "grey95")
  expect_identical(h2$font$face, "Arial")
  expect_true(h2$font$bold)
  expect_true(h2$column$rule$show)
  expect_identical(h2$fill$color, topictable_color("grey95"))
  expect_error(update(h1, fill_stripe = "red"), class = "topictable_error_disallowed")

  # Extracted subgroup from root remembers slot defaults and disallowed rules.
  root <- topictable_options()
  hf_upd <- update(root$header$font, size = 10)
  expect_true(hf_upd$bold)
  expect_identical(hf_upd$size, "10pt")
  expect_error(update(root$header$fill, stripe = "red"), class = "topictable_error_disallowed")
  expect_error(update(root$topic$column, rule_width = 1), class = "topictable_error_disallowed")

  # Subgroup overlay onto root .base preserves untouched sibling fields.
  b <- topictable_options(header_font_face = "Arial", header_repeating = FALSE)
  h_part <- topictable_options_header(font = topictable_options_font(size = 9))
  merged <- topictable_options(.base = b, header = h_part)
  expect_false(merged$header$repeating)
  expect_identical(merged$header$font$face, "Arial")
  expect_identical(merged$header$font$size, "9pt")
  expect_true(merged$header$font$bold)
})

# ==============================================================================
# List round-trip & session default resolution
# ==============================================================================

test_that("as_topictable_options(as.list(x)) round-trips identically", {
  def <- topictable_options()
  def_list <- as.list(def)
  expect_true(is.list(def_list) && !is.object(def_list))
  expect_true(is.list(def_list$header) && !is.object(def_list$header))
  expect_true(is.list(def_list$header$column$rule) && !is.object(def_list$header$column$rule))
  expect_identical(as_topictable_options(def_list), def)

  rich <- topictable_options(
    na_text = "--",
    minus_sign = FALSE,
    rule_width = 0.75,
    rule_color = topictable_color("grey40", alpha = 0.8),
    frame_top = FALSE,
    grid_show = NA,
    font_face = c("Inter", "Arial"),
    font_size = 9.5,
    fill_color = "white",
    fill_stripe = "grey96",
    inset = c(x = 6, y = 3),
    gutter_column = 2,
    header_font_bold = NA,
    header_fill = "teal",
    header_column_rule_width = 1,
    topic_layout = c(Part = "header", Subject = "column"),
    topic_continued = NA,
    topic_rule = TRUE,
    topic_keep_groups_min_fill = 0.75,
    page_orientation = "landscape",
    page_limit = 1.5,
    figure_caption_position = "bottom"
  )
  rebuilt <- as_topictable_options(as.list(rich))
  expect_identical(rebuilt, rich)
  expect_null(rebuilt$grid$show)
  expect_null(rebuilt$header$font$bold)
  expect_null(rebuilt$topic$continued)
  expect_identical(as_topictable_options(rich), rich)
  expect_identical(as_topictable_options(NULL), def)
  expect_identical(as_topictable_options(NULL, .base = rich), rich)
})

test_that("as_topictable_options_<group>() generics, round-trips, and list .base parity hold for every group", {
  specs <- topictable:::.option_group_specs
  ns <- asNamespace("topictable")

  for (g in names(specs)) {
    spec <- specs[[g]]
    ctor <- get(spec$constructor, envir = ns)
    as_fn <- get(spec$coercer, envir = ns)

    # S3 methods are registered for NULL, list, own class, and default.
    for (cls in c("NULL", "list", spec$class, "default")) {
      expect_true(is.function(utils::getS3method(spec$coercer, cls, envir = ns)), info = paste(g, cls))
    }

    # NULL and empty list return the group's defaults.
    def_obj <- ctor()
    expect_identical(as_fn(NULL), def_obj, info = paste("NULL:", g))
    expect_identical(as_fn(list()), def_obj, info = paste("empty list:", g))
    expect_identical(as_fn(as.list(def_obj)), def_obj, info = paste("default round-trip:", g))

    # Unsupported types, unnamed lists, unknown names, and wrong group classes error.
    expect_error(as_fn(123), class = "topictable_error_options")
    expect_error(as_fn(data.frame(a = 1)), class = "topictable_error_options")
    expect_error(as_fn(list(1)), class = "topictable_error_options")
    expect_error(as_fn(list(bogus = 1)), class = "topictable_error_options")
    wrong_obj <- if (identical(g, "font")) topictable_options_rule() else topictable_options_font()
    expect_error(as_fn(wrong_obj), class = "topictable_error_options")

    # Enumerate two distinct direct fields of `g` to test coercion, round-trip,
    # list vs object `.base` parity (with and without `.disallowed`), and
    # validation before exclusion.
    all_fields <- c(.test_spec_names(spec$leaves), .test_spec_names(spec$subgroups))
    fld1 <- all_fields[[1L]]
    fld2 <- all_fields[[2L]]
    fc1 <- .test_field_case(g, fld1)
    fc2 <- .test_field_case(g, fld2)

    two_nested <- c(fc1$valid_nested, fc2$valid_nested)
    two_flat <- c(fc1$valid_flat, fc2$valid_flat)
    obj <- do.call(ctor, two_nested)

    # Coercion from nested and flattened lists matches constructor.
    expect_identical(as_fn(two_nested), obj, info = paste("nested coerce:", g))
    expect_identical(as_fn(two_flat), obj, info = paste("flat coerce:", g))

    # Self-class method re-validates and catches post-construction mutations.
    expect_identical(as_fn(obj), obj, info = paste("self re-validate:", g))
    mut_bad <- .test_set_nested(obj, fc1$path, fc1$bad)
    err_mut <- expect_error(as_fn(mut_bad), class = paste0("topictable_error_", fc1$leaf))
    expect_s3_class(err_mut, "topictable_error_options")
    mut_unknown <- obj
    mut_unknown$bogus <- 1
    expect_error(as_fn(mut_unknown), class = "topictable_error_options")

    # Round-trip through as.list().
    expect_identical(as_fn(as.list(obj)), obj, info = paste("round-trip:", g))

    # `.base = <list>` and `.base = as_topictable_options_<g>(<list>)` match
    # identically (without and with `.disallowed`).
    expect_identical(
      ctor(.base = two_nested),
      ctor(.base = as_fn(two_nested)),
      info = paste(".base parity:", g)
    )
    expect_identical(
      ctor(.base = two_flat),
      ctor(.base = as_fn(two_flat)),
      info = paste(".base flat parity:", g)
    )

    dis_from_list <- ctor(.base = two_nested, .disallowed = fld1)
    dis_from_obj <- ctor(.base = as_fn(two_nested), .disallowed = fld1)
    expect_identical(dis_from_list, dis_from_obj, info = paste(".base disallowed parity:", g))
    expect_null(dis_from_list[[fld1]], info = paste(".base disallowed dropped:", g, fld1))
    expect_identical(
      .test_get_nested(dis_from_list, fc2$path),
      fc2$expected,
      info = paste(".base allowed sibling kept:", g, fld2)
    )

    # Invalid value in a list `.base` errors even when that field is disallowed
    # at the mount (validation happens before exclusion).
    err_bad_base <- expect_error(
      ctor(.base = fc1$bad_nested, .disallowed = fld1),
      class = paste0("topictable_error_", fc1$leaf)
    )
    expect_s3_class(err_bad_base, "topictable_error_options")
    expect_s3_class(err_bad_base, "topictable_error")
  }

  # Also verify every real mount-level disallowed slot in the options tree.
  facts <- .test_collect_tree_facts()
  for (d in facts$disallowed_slots) {
    g <- d$group
    ctor <- get(specs[[g]]$constructor, envir = ns)
    as_fn <- get(specs[[g]]$coercer, envir = ns)
    fc <- .test_field_case(g, d$field)

    from_list <- ctor(.base = fc$valid_nested, .disallowed = d$field)
    from_obj <- ctor(.base = as_fn(fc$valid_nested), .disallowed = d$field)
    expect_identical(from_list, from_obj, info = paste("mount .base parity:", d$key))
    expect_null(from_list[[d$field]], info = paste("mount .base dropped:", d$key))

    err_mount <- expect_error(
      ctor(.base = fc$bad_nested, .disallowed = d$field),
      class = paste0("topictable_error_", fc$leaf)
    )
    expect_s3_class(err_mount, "topictable_error_options")
    expect_s3_class(err_mount, "topictable_error")
  }
})

test_that(".resolve_table_options merges plain lists onto session default and replaces with object", {
  old_opt <- options(topictable.options = NULL)
  on.exit(options(old_opt), add = TRUE)

  # No session default.
  expect_identical(topictable:::.resolve_table_options(NULL), topictable_options())
  expect_identical(
    topictable:::.resolve_table_options(list(font_size = 9)),
    topictable_options(font_size = 9)
  )

  # Session default as topictable_options object.
  session_theme <- topictable_options(
    font_face = "Inter",
    font_size = 9.5,
    topic_rule = TRUE,
    topic_continued = "(cont.)"
  )
  options(topictable.options = session_theme)
  expect_identical(topictable:::.resolve_table_options(NULL), session_theme)

  # Plain list deep-merges onto session default (flat and nested).
  m_flat <- topictable:::.resolve_table_options(list(font_size = 8.5, topic_continued = NA))
  expect_identical(m_flat$font$face, "Inter")
  expect_identical(m_flat$font$size, "8.5pt")
  expect_true(m_flat$topic$rule$show)
  expect_null(m_flat$topic$continued)

  m_nested <- topictable:::.resolve_table_options(list(font = list(size = 8.5)))
  expect_identical(m_nested$font$face, "Inter")
  expect_identical(m_nested$font$size, "8.5pt")
  expect_true(m_nested$topic$rule$show)

  # Full topictable_options object replaces session default verbatim.
  override <- topictable_options(font_size = 11)
  expect_identical(topictable:::.resolve_table_options(override), override)
  expect_null(topictable:::.resolve_table_options(override)$font$face)
  expect_false(topictable:::.resolve_table_options(override)$topic$rule$show)

  # Session default as plain list.
  options(topictable.options = list(font_face = "Arial", topic_rule = TRUE))
  expect_identical(
    topictable:::.resolve_table_options(list(font_size = 9)),
    topictable_options(font_face = "Arial", font_size = 9, topic_rule = TRUE)
  )

  # Invalid options argument aborts with topictable_error_options.
  expect_error(topictable:::.resolve_table_options("bad"), class = "topictable_error_options")
  expect_error(topictable:::.resolve_table_options(data.frame(a = 1)), class = "topictable_error_options")
  expect_error(topictable:::.resolve_table_options(topictable_options_font()), class = "topictable_error_options")
})

# ==============================================================================
# Printing, formatting, locale safety, and container errors
# ==============================================================================

test_that("format() and print() show compact diffs, defaults, and all = TRUE", {
  def <- topictable_options()
  def_lines <- format(def)
  expect_length(def_lines, 1L)
  expect_true(grepl("<topictable_options>", def_lines, fixed = TRUE))
  expect_true(grepl("default", def_lines, fixed = TRUE))
  expect_true(grepl("print(x, all = TRUE)", def_lines, fixed = TRUE))

  all_def <- format(def, all = TRUE)
  expect_identical(all_def[[1L]], "<topictable_options> (defaults)")
  expect_true(any(grepl("minus_sign: TRUE", all_def, fixed = TRUE)))
  expect_true(any(grepl("na_text: NA", all_def, fixed = TRUE)))
  expect_false(any(grepl("stripe:", all_def[seq(which(grepl("^  header:$", all_def)), length(all_def))], fixed = TRUE)))

  mod <- topictable_options(
    font_face = "Arial",
    font_size = 9,
    header_column_rule_width = 1,
    topic_rule = TRUE
  )
  mod_lines <- format(mod)
  expect_identical(mod_lines[[1L]], "<topictable_options> (4 modified)")
  expect_true(any(grepl("face: \"Arial\" (default: NA)", mod_lines, fixed = TRUE)))
  expect_true(any(grepl("size: \"9pt\" (default: NA)", mod_lines, fixed = TRUE)))
  expect_true(any(grepl("width: \"1pt\" (default: NA)", mod_lines, fixed = TRUE)))
  expect_true(any(grepl("show: TRUE (default: FALSE)", mod_lines, fixed = TRUE)))
  expect_false(any(grepl("minus_sign", mod_lines, fixed = TRUE)))

  mod_all <- format(mod, all = TRUE)
  expect_identical(mod_all[[1L]], "<topictable_options> (4 modified)")
  expect_true(any(grepl("\\* face: \"Arial\"", mod_all)))
  expect_true(any(grepl("minus_sign: TRUE", mod_all, fixed = TRUE)))

  # Standalone leaf group printing.
  f_empty <- topictable_options_font()
  f_empty_lines <- format(f_empty)
  expect_length(f_empty_lines, 1L)
  expect_true(grepl("<topictable_options_font>", f_empty_lines, fixed = TRUE))
  expect_true(grepl("print(x, all = TRUE)", f_empty_lines, fixed = TRUE))

  f_set <- topictable_options_font(face = "Arial", size = 9)
  f_lines <- format(f_set)
  expect_identical(f_lines[[1L]], "<topictable_options_font> (2 set)")
  expect_true(any(grepl("face: \"Arial\"", f_lines, fixed = TRUE)))
  expect_true(any(grepl("size: \"9pt\"", f_lines, fixed = TRUE)))
  expect_false(any(grepl("italic", f_lines, fixed = TRUE)))
  expect_true(any(grepl("italic: NA", format(f_set, all = TRUE), fixed = TRUE)))

  # print() returns x invisibly.
  expect_output(ret <- print(mod), "<topictable_options> \\(4 modified\\)")
  expect_identical(ret, mod)

  # Invalid `all` argument errors.
  expect_error(format(def, all = NA), class = "topictable_error_options")
  expect_error(format(def, all = "yes"), class = "topictable_error_options")
})

test_that("numeric lengths and formatting are immune to options(OutDec = ',')", {
  old_dec <- options(OutDec = ",")
  on.exit(options(old_dec), add = TRUE)

  opts <- topictable_options(
    font_size = 9.5,
    topic_rule_width = 0.25,
    topic_keep_groups_min_fill = 0.75
  )
  expect_identical(opts$font$size, "9.5pt")
  expect_identical(opts$topic$rule$width, "0.25pt")
  expect_true(any(grepl("0\\.75", format(opts))))
})

test_that("container, name, routing, and metadata errors signal topictable_error_options", {
  # Unknown options and partial formal prefixes (no partial matching because `...` is first).
  expect_error(topictable_options(bogus = 1), class = "topictable_error_options")
  expect_error(topictable_options(header_bogus = 1), class = "topictable_error_options")
  expect_error(topictable_options(header_ = 1), class = "topictable_error_options")
  expect_error(topictable_options_font(bogus = 1), class = "topictable_error_options")

  err_fac <- expect_error(topictable_options_font(fac = "Z"), class = "topictable_error_options")
  expect_s3_class(err_fac, "topictable_error")
  expect_true(grepl("Unknown option", conditionMessage(err_fac), fixed = TRUE))

  err_f <- expect_error(topictable_options(f = 1), class = "topictable_error_options")
  expect_s3_class(err_f, "topictable_error")
  expect_true(grepl("Unknown option", conditionMessage(err_f), fixed = TRUE))

  err_label <- expect_error(topictable_options_topic(label = "x"), class = "topictable_error_options")
  expect_s3_class(err_label, "topictable_error")
  expect_true(grepl("Unknown option", conditionMessage(err_label), fixed = TRUE))

  # Unnamed / duplicate / blank names in ... and plain lists.
  expect_error(topictable_options_gutter(1, 2, 3), class = "topictable_error_options")
  expect_error(topictable_options(font_size = 9, font_size = 10), class = "topictable_error_options")
  expect_error(as_topictable_options(list(9)), class = "topictable_error_options")
  expect_error(as_topictable_options(stats::setNames(list(9), NA_character_)), class = "topictable_error_options")
  expect_error(as_topictable_options(stats::setNames(list(9), " ")), class = "topictable_error_options")
  expect_error(as_topictable_options(list(font_size = 9, font_size = 10)), class = "topictable_error_options")
  expect_error(as_topictable_options(list(font = list(9))), class = "topictable_error_options")

  # Wrong container types for as_topictable_options().
  expect_error(as_topictable_options(123), class = "topictable_error_options")
  expect_error(as_topictable_options(data.frame(a = 1)), class = "topictable_error_options")
  err_sub <- expect_error(as_topictable_options(topictable_options_font()), class = "topictable_error_options")
  expect_true(grepl("topictable_options\\(font = x\\)", conditionMessage(err_sub)))

  # Wrong subgroup class in a slot.
  expect_error(topictable_options(font = topictable_options_rule()), class = "topictable_error_options")

  # Invalid .base and .disallowed.
  expect_error(topictable_options(.base = 123), class = "topictable_error_options")
  expect_error(topictable_options(.base = topictable_options_font()), class = "topictable_error_options")
  expect_error(as_topictable_options(list(), .base = 123), class = "topictable_error_options")
  expect_error(topictable_options_font(.disallowed = 1), class = "topictable_error_options")
  expect_error(topictable_options_font(.disallowed = NA_character_), class = "topictable_error_options")
  expect_error(topictable_options_font(.disallowed = "nonexistent"), class = "topictable_error_options")
})

test_that("a standalone group with a leaf set to NA keeps it through as.list() and still clears a base", {
  f <- topictable_options_font(size = NA)
  expect_identical(attr(f, "set"), "size")
  expect_identical(as.list(f), list(face = NULL, size = NA, color = NULL, bold = NULL, italic = NULL))
  rebuilt <- as_topictable_options_font(as.list(f))
  expect_identical(rebuilt, f)
  base <- topictable_options(font_size = 9)
  expect_null(topictable_options(font = rebuilt, .base = base)$font$size)
  expect_identical(topictable_options(font = topictable_options_font(), .base = base)$font$size, "9pt")
})

test_that("NULL in the session option or a plain-list .base keeps the value; NA clears it", {
  old <- options(topictable.options = topictable_options(font_size = 9, topic_continued = "(cont.)"))
  on.exit(options(old), add = TRUE)
  kept <- topictable:::.resolve_table_options(list(font_size = NULL, topic_continued = NULL))
  expect_identical(kept$font$size, "9pt")
  expect_identical(kept$topic$continued, "(cont.)")
  cleared <- topictable:::.resolve_table_options(list(font_size = NA, topic_continued = NA))
  expect_null(cleared$font$size)
  expect_null(cleared$topic$continued)

  options(topictable.options = NULL)
  expect_identical(
    topictable_options(.base = list(topic = list(continued = NULL)))$topic$continued,
    "(continued)"
  )
  expect_null(topictable_options(.base = list(topic = list(continued = NA)))$topic$continued)
})

test_that("every subgroup of every group resets with NA and is kept with NULL", {
  ns <- asNamespace("topictable")
  for (g in names(topictable:::.option_group_specs)) {
    spec <- topictable:::.option_group_specs[[g]]
    ctor <- get(spec$constructor, envir = ns)
    def_obj <- ctor()
    for (sg in .test_spec_names(spec$subgroups)) {
      na_args <- list()
      na_args[sg] <- list(NA)
      expect_identical(do.call(ctor, na_args)[[sg]], def_obj[[sg]], info = paste(g, sg))
      null_args <- list()
      null_args[sg] <- list(NULL)
      expect_identical(do.call(ctor, c(list(.base = def_obj), null_args)), def_obj, info = paste(g, sg))
    }
  }
})

test_that("a subgroup reset inside a pre-built group clears that subgroup of a base, and keeps its siblings", {
  base <- topictable_options(header_font_bold = FALSE, header_font_size = 9, header_fill = "red")
  out <- topictable_options(.base = base, header = topictable_options_header(font = NA))
  expect_identical(out$header$font$bold, TRUE)
  expect_null(out$header$font$size)
  expect_identical(out$header$fill$color, base$header$fill$color)
})
