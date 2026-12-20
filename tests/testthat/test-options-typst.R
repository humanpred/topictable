# Enumerating tests verifying that every leaf option in `.option_group_specs`
# reaches the emitted Typst source (with defaults matching default output,
# valid non-default values producing the exact expected Typst line or argument,
# and invalid values signaling their classed error).

.test_typst_spec_names <- function(x) {
  nms <- names(x)
  if (is.null(nms)) character(0) else nms
}

.test_typst_collect_routes <- function(group = "root", path = character(0),
                                       disallowed = character(0)) {
  specs <- topictable:::.option_group_specs
  spec <- specs[[group]]
  routes <- list()
  for (lf in setdiff(.test_typst_spec_names(spec$leaves), disallowed)) {
    full_path <- c(path, lf)
    key <- paste(full_path, collapse = "_")
    routes[[key]] <- list(key = key, path = full_path, group = group, leaf = lf)
  }
  for (s in setdiff(.test_typst_spec_names(spec$subgroups), disallowed)) {
    sub_spec <- spec$subgroups[[s]]
    routes <- c(
      routes,
      .test_typst_collect_routes(
        group = sub_spec$group,
        path = c(path, s),
        disallowed = sub_spec$disallowed
      )
    )
  }
  routes
}

.test_typst_get_nested <- function(obj, path) {
  cur <- obj
  for (seg in path) {
    cur <- cur[[seg]]
  }
  cur
}

.test_typst_fixture <- function() {
  data.frame(
    Part = c("P1", "P1", "P1", "P2", "P2"),
    Subject = c("S1", "", NA, "S2", "S2"),
    Param = c("Cmax", "Tmax", "AUC", "Cmax", "Tmax"),
    Value = c(-1.5, NA, 3.2, 4.1, -0.5)
  )
}

# Build the Typst source vector for a route test entry given a list of option
# overrides (empty for baseline / default).
.test_typst_emit <- function(kind, base_opts = list(), override = list()) {
  d <- .test_typst_fixture()
  all_opts <- base_opts
  for (nm in names(override)) {
    all_opts[nm] <- list(override[[nm]])
  }
  switch(
    kind,
    plain = format(do.call(topic_table, c(list(d), all_opts))),
    plain_hc = format(do.call(topic_table, c(list(d, header_cols = 1), all_opts))),
    topic = format(do.call(topic_table, c(list(d, topic_cols = c("Part", "Subject")), all_opts))),
    page = do.call(topic_table_page_open, c(list(list(topic_table(d))), all_opts)),
    figure = unname(do.call(typst_figure_rules, all_opts)),
    stop("Unknown test kind: ", kind)
  )
}

# Build the exact plain-table `table.header(...)` line for
# `.test_typst_fixture()` with each column name formatted by `fmt`.
.test_plain_header_line <- function(fmt) {
  cols <- c("Part", "Subject", "Param", "Value")
  sprintf(
    "  table.header(repeat: true, table.hline(), %s, table.hline(),),",
    paste(sprintf(fmt, cols), collapse = ", ")
  )
}

# Check whether `seq_lines` appears as an exact contiguous run inside `lines`.
.test_has_exact_lines <- function(lines, seq_lines) {
  n <- length(lines)
  k <- length(seq_lines)
  if (k == 0L || k > n) {
    return(FALSE)
  }
  for (i in seq_len(n - k + 1L)) {
    if (identical(lines[i:(i + k - 1L)], seq_lines)) {
      return(TRUE)
    }
  }
  FALSE
}

# Exact per-route Typst verification table covering all 102 reachable leaf
# routes in `.option_group_specs`. Adding a new option to the spec table fails
# the completeness gate below until added here.
.test_typst_route_cases <- list(
  na_text = list(
    kind = "plain", val = "--", bad = "",
    default_line = "  [P1], [], [Tmax], [],",
    override_line = "  [P1], [], [Tmax], [\\-\\-],"
  ),
  minus_sign = list(
    kind = "plain", val = FALSE, bad = "no",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [P1], [S1], [Cmax], [\\-1.5],"
  ),
  rule_width = list(
    kind = "plain", val = 1.5, bad = 0,
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: 1.5pt),"
  ),
  rule_color = list(
    kind = "plain", val = "grey50", bad = "not_a_color",
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: (paint: rgb(\"#7f7f7fff\"))),"
  ),
  rule_style = list(
    kind = "plain", val = "dashed", bad = "double",
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: (dash: \"dashed\")),"
  ),
  frame_top_show = list(
    kind = "plain", val = FALSE, bad = "no",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),"
  ),
  frame_top_width = list(
    kind = "plain", val = 2, bad = -1,
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(stroke: 2pt), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),"
  ),
  frame_top_color = list(
    kind = "plain", val = "navy", bad = "badcolor",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(stroke: (paint: rgb(\"#000080ff\"))), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),"
  ),
  frame_top_style = list(
    kind = "plain", val = "dotted", bad = "wavy",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(stroke: (dash: \"dotted\")), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),"
  ),
  frame_bottom_show = list(
    kind = "plain", val = FALSE, bad = 1,
    default_line = "  table.hline(),",
    override_seq = c(
      "  [P2], [S2], [Tmax], [\\u{2212}0.5],",
      ")"
    ),
    override_absent = "  table.hline(),"
  ),
  frame_bottom_width = list(
    kind = "plain", val = 2, bad = "0pt",
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: 2pt),"
  ),
  frame_bottom_color = list(
    kind = "plain", val = "firebrick", bad = "#12",
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: (paint: rgb(\"#b22222ff\"))),"
  ),
  frame_bottom_style = list(
    kind = "plain", val = "dashed", bad = "zig",
    default_line = "  table.hline(),",
    override_line = "  table.hline(stroke: (dash: \"dashed\")),"
  ),
  grid_show = list(
    kind = "plain", val = TRUE, bad = "yes",
    default_line = "  stroke: none,",
    override_line = "  stroke: 0.5pt,"
  ),
  grid_width = list(
    kind = "plain", base = list(grid_show = TRUE), val = 1.2, bad = 0,
    default_line = "  stroke: 0.5pt,",
    override_line = "  stroke: 1.2pt,"
  ),
  grid_color = list(
    kind = "plain", base = list(grid_show = TRUE), val = "#cccccc", bad = "bogus",
    default_line = "  stroke: 0.5pt,",
    override_line = "  stroke: (thickness: 0.5pt, paint: rgb(\"#ccccccff\")),"
  ),
  grid_style = list(
    kind = "plain", base = list(grid_show = TRUE), val = "dotted", bad = "double",
    default_line = "  stroke: 0.5pt,",
    override_line = "  stroke: (thickness: 0.5pt, dash: \"dotted\"),"
  ),
  font_face = list(
    kind = "plain", val = c("New Computer Modern", "Libertinus Serif"), bad = "",
    default_absent = "  #set text(",
    override_line = "  #set text(font: (\"New Computer Modern\", \"Libertinus Serif\",))"
  ),
  font_size = list(
    kind = "plain", val = 9.5, bad = -2,
    default_absent = "  #set text(",
    override_line = "  #set text(size: 9.5pt)"
  ),
  font_color = list(
    kind = "plain", val = "steelblue", bad = "notacolor",
    default_absent = "  #set text(",
    override_line = "  #set text(fill: rgb(\"#4682b4ff\"))"
  ),
  font_bold = list(
    kind = "plain", val = TRUE, bad = "bold",
    default_absent = "  #set text(",
    override_line = "  #set text(weight: \"bold\")"
  ),
  font_italic = list(
    kind = "plain", val = TRUE, bad = "italic",
    default_absent = "  #set text(",
    override_line = "  #set text(style: \"italic\")"
  ),
  fill_color = list(
    kind = "plain", val = "#f5f5f5", bad = "bogus",
    default_absent = "  fill:",
    override_line = "  fill: rgb(\"#f5f5f5ff\"),"
  ),
  fill_stripe = list(
    kind = "plain", val = "#f2f2f2", bad = "bogus",
    default_absent = "  fill:",
    override_line = "  fill: (x, y) => if y > 0 and calc.rem(y, 2) == 0 { rgb(\"#f2f2f2ff\") } else { none },"
  ),
  align_numeric = list(
    kind = "plain", val = "center", bad = "justify",
    default_line = "  align: (left, left, left, right,),",
    override_line = "  align: (left, left, left, center,),"
  ),
  align_other = list(
    kind = "plain", val = "right", bad = "justify",
    default_line = "  align: (left, left, left, right,),",
    override_line = "  align: (right, right, right, right,),"
  ),
  align_vertical = list(
    kind = "plain", val = "middle", bad = "horizon",
    default_line = "  align: (left, left, left, right,),",
    override_line = "  align: (left + horizon, left + horizon, left + horizon, right + horizon,),"
  ),
  inset_all = list(
    kind = "plain", val = 4, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: 4pt)"
  ),
  inset_x = list(
    kind = "plain", val = 6, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (x: 6pt))"
  ),
  inset_y = list(
    kind = "plain", val = 3, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (y: 3pt))"
  ),
  inset_top = list(
    kind = "plain", val = 2, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (top: 2pt))"
  ),
  inset_bottom = list(
    kind = "plain", val = 5, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (bottom: 5pt))"
  ),
  inset_left = list(
    kind = "plain", val = 7, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (left: 7pt))"
  ),
  inset_right = list(
    kind = "plain", val = 8, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(inset: (right: 8pt))"
  ),
  gutter_column = list(
    kind = "plain", val = 4, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(column-gutter: 4pt)"
  ),
  gutter_row = list(
    kind = "plain", val = 2, bad = -1,
    default_absent = "  #set table(",
    override_line = "  #set table(row-gutter: 2pt)"
  ),
  header_repeating = list(
    kind = "plain", val = FALSE, bad = "no",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: false, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),"
  ),
  header_font_face = list(
    kind = "plain", val = "New Computer Modern", bad = "",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("[#text(font: \"New Computer Modern\", weight: \"bold\")[%s]]")
  ),
  header_font_size = list(
    kind = "plain", val = 11, bad = 0,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("[#text(size: 11pt, weight: \"bold\")[%s]]")
  ),
  header_font_color = list(
    kind = "plain", val = "#1f2937", bad = "badcolor",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("[#text(fill: rgb(\"#1f2937ff\"), weight: \"bold\")[%s]]")
  ),
  header_font_bold = list(
    kind = "plain", val = FALSE, bad = "no",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("[#text(weight: \"regular\")[%s]]")
  ),
  header_font_italic = list(
    kind = "plain", val = TRUE, bad = "yes",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("[#text(weight: \"bold\", style: \"italic\")[%s]]")
  ),
  header_fill_color = list(
    kind = "plain", val = "#eef2f7", bad = "badcolor",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(fill: rgb(\"#eef2f7ff\"), [*%s*])")
  ),
  header_align_horizontal = list(
    kind = "plain", val = "center", bad = "justify",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(align: center, [*%s*])")
  ),
  header_align_vertical = list(
    kind = "plain", val = "bottom", bad = "horizon",
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(align: bottom, [*%s*])")
  ),
  header_inset_all = list(
    kind = "plain", val = 6, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: 6pt, [*%s*])")
  ),
  header_inset_x = list(
    kind = "plain", val = 8, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (x: 8pt), [*%s*])")
  ),
  header_inset_y = list(
    kind = "plain", val = 4, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (y: 4pt), [*%s*])")
  ),
  header_inset_top = list(
    kind = "plain", val = 3, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (top: 3pt), [*%s*])")
  ),
  header_inset_bottom = list(
    kind = "plain", val = 5, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (bottom: 5pt), [*%s*])")
  ),
  header_inset_left = list(
    kind = "plain", val = 7, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (left: 7pt), [*%s*])")
  ),
  header_inset_right = list(
    kind = "plain", val = 9, bad = -1,
    default_line = .test_plain_header_line("[*%s*]"),
    override_line = .test_plain_header_line("table.cell(inset: (right: 9pt), [*%s*])")
  ),
  header_rule_show = list(
    kind = "plain", val = FALSE, bad = "no",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*],),"
  ),
  header_rule_width = list(
    kind = "plain", val = 1.5, bad = 0,
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(stroke: 1.5pt),),"
  ),
  header_rule_color = list(
    kind = "plain", val = "red", bad = "badcolor",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(stroke: (paint: rgb(\"#ff0000ff\"))),),"
  ),
  header_rule_style = list(
    kind = "plain", val = "dashed", bad = "double",
    default_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(),),",
    override_line = "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], [*Param*], [*Value*], table.hline(stroke: (dash: \"dashed\")),),"
  ),
  header_column_rule_show = list(
    kind = "plain_hc", val = FALSE, bad = "no",
    default_line = "  table.vline(x: 1),",
    override_seq = c(
      "  stroke: none,",
      .test_plain_header_line("[*%s*]")
    ),
    override_absent = "  table.vline("
  ),
  header_column_rule_width = list(
    kind = "plain_hc", val = 1.25, bad = 0,
    default_line = "  table.vline(x: 1),",
    override_line = "  table.vline(x: 1, stroke: 1.25pt),"
  ),
  header_column_rule_color = list(
    kind = "plain_hc", val = "blue", bad = "badcolor",
    default_line = "  table.vline(x: 1),",
    override_line = "  table.vline(x: 1, stroke: (paint: rgb(\"#0000ffff\"))),"
  ),
  header_column_rule_style = list(
    kind = "plain_hc", val = "dotted", bad = "double",
    default_line = "  table.vline(x: 1),",
    override_line = "  table.vline(x: 1, stroke: (dash: \"dotted\")),"
  ),
  header_column_font_face = list(
    kind = "plain_hc", val = "New Computer Modern", bad = "",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [#text(font: \"New Computer Modern\")[P1]], [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_font_size = list(
    kind = "plain_hc", val = 8, bad = 0,
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [#text(size: 8pt)[P1]], [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_font_color = list(
    kind = "plain_hc", val = "navy", bad = "badcolor",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [#text(fill: rgb(\"#000080ff\"))[P1]], [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_font_bold = list(
    kind = "plain_hc", val = TRUE, bad = "yes",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [#text(weight: \"bold\")[P1]], [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_font_italic = list(
    kind = "plain_hc", val = TRUE, bad = "yes",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  [#text(style: \"italic\")[P1]], [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_fill_color = list(
    kind = "plain_hc", val = "#f0f4f8", bad = "badcolor",
    default_line = "  [P1], [S1], [Cmax], [\\u{2212}1.5],",
    override_line = "  table.cell(fill: rgb(\"#f0f4f8ff\"), [P1]), [S1], [Cmax], [\\u{2212}1.5],"
  ),
  header_column_align_horizontal = list(
    kind = "plain_hc", val = "center", bad = "justify",
    default_line = "  align: (left, left, left, right,),",
    override_line = "  align: (center, left, left, right,),"
  ),
  header_column_align_vertical = list(
    kind = "plain_hc", val = "middle", bad = "horizon",
    default_line = "  align: (left, left, left, right,),",
    override_line = "  align: (left + horizon, left, left, right,),"
  ),
  topic_layout = list(
    kind = "topic", val = "header", bad = "row",
    default_line = "    0,",
    override_line = "    2,"
  ),
  topic_labels = list(
    kind = "topic", base = list(topic_layout = "header"), val = TRUE, bad = "yes",
    default_line = "  ([P1], [P2],),",
    override_line = "  ([Part: P1], [Part: P2],),"
  ),
  topic_label_sep = list(
    kind = "topic", base = list(topic_layout = "header", topic_labels = TRUE), val = " = ", bad = "",
    default_line = "  ([Part: P1], [Part: P2],),",
    override_line = "  ([Part \\= P1], [Part \\= P2],),"
  ),
  topic_continued = list(
    kind = "topic", val = "(cont.)", bad = "",
    default_line = "#let topictable-topic-continued = [ (continued)]",
    override_line = "#let topictable-topic-continued = [ (cont.)]"
  ),
  topic_missing_text = list(
    kind = "topic", base = list(topic_layout = "header"), val = "N/A", bad = "",
    default_line = "  ([S1], [(blank)], [(missing)], [S2],),",
    override_line = "  ([S1], [(blank)], [N\\/A], [S2],),"
  ),
  topic_blank_text = list(
    kind = "topic", base = list(topic_layout = "header"), val = "(empty)", bad = "",
    default_line = "  ([S1], [(blank)], [(missing)], [S2],),",
    override_line = "  ([S1], [(empty)], [(missing)], [S2],),"
  ),
  topic_keep_groups = list(
    kind = "topic", val = FALSE, bad = "no",
    default_line = "#let topictable-topic-plan(form, avail, cols, line) = {",
    override_seq = c(
      "  let cols = topictable-topic-narrow(0, size.width, topictable-topic-head.with(claim: claim), topictable-topic-plain)",
      "  [#metadata((caption: none, asked: (\"column\", \"column\",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    0,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head.with(claim: claim),",
      "    topictable-topic-plain,",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "  )"
    ),
    override_absent = "topictable-topic-plan"
  ),
  topic_keep_groups_min_fill = list(
    kind = "topic", val = 0.75, bad = 1.5,
    default_line = "  let min-fill = 0.5",
    override_line = "  let min-fill = 0.75"
  ),
  topic_rule_show = list(
    kind = "topic", val = TRUE, bad = "yes",
    default_absent = "y: number + group",
    override_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })"
  ),
  topic_rule_width = list(
    kind = "topic", base = list(topic_rule = TRUE), val = 1, bad = 0,
    default_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })",
    override_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: 1pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 1pt) })"
  ),
  topic_rule_color = list(
    kind = "topic", base = list(topic_rule = TRUE), val = "grey50", bad = "badcolor",
    default_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })",
    override_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: (thickness: 0.5pt, paint: rgb(\"#7f7f7fff\"))) } else { table.hline(y: number + group, start: start - 1 - form, stroke: (thickness: 0.5pt, paint: rgb(\"#7f7f7fff\"))) })"
  ),
  topic_rule_style = list(
    kind = "topic", base = list(topic_rule = TRUE), val = "dashed", bad = "double",
    default_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })",
    override_line = "      cells.push(if start <= form { table.hline(y: number + group, stroke: (thickness: 0.5pt, dash: \"dashed\")) } else { table.hline(y: number + group, start: start - 1 - form, stroke: (thickness: 0.5pt, dash: \"dashed\")) })"
  ),
  topic_column_font_face = list(
    kind = "topic", val = "New Computer Modern", bad = "",
    default_line = "  ([P1], [P2],),",
    override_line = "  ([#text(font: \"New Computer Modern\")[P1]], [#text(font: \"New Computer Modern\")[P2]],),"
  ),
  topic_column_font_size = list(
    kind = "topic", val = 8.5, bad = 0,
    default_line = "  ([P1], [P2],),",
    override_line = "  ([#text(size: 8.5pt)[P1]], [#text(size: 8.5pt)[P2]],),"
  ),
  topic_column_font_color = list(
    kind = "topic", val = "navy", bad = "badcolor",
    default_line = "  ([P1], [P2],),",
    override_line = "  ([#text(fill: rgb(\"#000080ff\"))[P1]], [#text(fill: rgb(\"#000080ff\"))[P2]],),"
  ),
  topic_column_font_bold = list(
    kind = "topic", val = TRUE, bad = "yes",
    default_line = "  ([P1], [P2],),",
    override_line = "  ([#text(weight: \"bold\")[P1]], [#text(weight: \"bold\")[P2]],),"
  ),
  topic_column_font_italic = list(
    kind = "topic", val = TRUE, bad = "yes",
    default_line = "  ([P1], [P2],),",
    override_line = "  ([#text(style: \"italic\")[P1]], [#text(style: \"italic\")[P2]],),"
  ),
  topic_column_fill_color = list(
    kind = "topic", val = "#f7f9fc", bad = "badcolor",
    default_line = "          cells.push(if span > 1 { table.cell(rowspan: span, breakable: false, body) } else { body })",
    override_line = "          cells.push(if span > 1 { table.cell(rowspan: span, breakable: false, fill: rgb(\"#f7f9fcff\"), body) } else { table.cell(fill: rgb(\"#f7f9fcff\"), body) })"
  ),
  topic_column_align_horizontal = list(
    kind = "topic", val = "center", bad = "justify",
    default_line = "    align: (left,) * (2 - form) + (left, right,),",
    override_line = "    align: (center,) * (2 - form) + (left, right,),"
  ),
  topic_column_align_vertical = list(
    kind = "topic", val = "middle", bad = "horizon",
    default_line = "    align: (left,) * (2 - form) + (left, right,),",
    override_line = "    align: (left + horizon,) * (2 - form) + (left, right,),"
  ),
  topic_heading_repeating = list(
    kind = "topic", base = list(topic_layout = "header"), val = FALSE, bad = "no",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, repeat: false, table.cell(colspan: 4 - form, align: left, line(group, strong("
  ),
  topic_heading_sep = list(
    kind = "topic", base = list(topic_layout = "header"), val = " | ", bad = "",
    default_line = "        range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([, ]),",
    override_line = "        range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([ | ]),"
  ),
  topic_heading_font_face = list(
    kind = "topic", base = list(topic_layout = "header"), val = "New Computer Modern", bad = "",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, text(font: \"New Computer Modern\", weight: \"bold\", "
  ),
  topic_heading_font_size = list(
    kind = "topic", base = list(topic_layout = "header"), val = 11, bad = 0,
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, text(size: 11pt, weight: \"bold\", "
  ),
  topic_heading_font_color = list(
    kind = "topic", base = list(topic_layout = "header"), val = "navy", bad = "badcolor",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, text(fill: rgb(\"#000080ff\"), weight: \"bold\", "
  ),
  topic_heading_font_bold = list(
    kind = "topic", base = list(topic_layout = "header"), val = FALSE, bad = "no",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, text(weight: \"regular\", "
  ),
  topic_heading_font_italic = list(
    kind = "topic", base = list(topic_layout = "header"), val = TRUE, bad = "yes",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, text(weight: \"bold\", style: \"italic\", "
  ),
  topic_heading_fill_color = list(
    kind = "topic", base = list(topic_layout = "header"), val = "#edf2f7", bad = "badcolor",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, fill: rgb(\"#edf2f7ff\"), line(group, strong("
  ),
  topic_heading_align_horizontal = list(
    kind = "topic", base = list(topic_layout = "header"), val = "center", bad = "justify",
    default_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, strong(",
    override_line = "      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: center, line(group, strong("
  ),
  page_orientation = list(
    kind = "page", val = "landscape", bad = "wide",
    default_line = "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)[",
    override_line = "#topictable-page((topictable-page-member-1,), asked: \"landscape\", limit: auto)["
  ),
  page_limit = list(
    kind = "page", val = 1.5, bad = 0,
    default_line = "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: auto)[",
    override_line = "#topictable-page((topictable-page-member-1,), asked: \"auto\", limit: 1.5)["
  ),
  figure_breakable = list(
    kind = "figure", val = FALSE, bad = "no",
    default_line = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: true)",
    override_line = "#show figure.where(kind: \"quarto-float-tbl\"): set block(breakable: false)"
  ),
  figure_caption_sticky = list(
    kind = "figure", val = FALSE, bad = "no",
    default_line = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)",
    override_line = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: false)"
  ),
  figure_caption_position = list(
    kind = "figure", val = "bottom", bad = "left",
    default_line = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: top): set block(sticky: true)",
    override_line = "#show figure.caption.where(kind: \"quarto-float-tbl\", position: bottom): set block(sticky: true)"
  )
)

test_that("every leaf in the option tree reaches Typst with default, exact override, and classed error", {
  routes <- .test_typst_collect_routes()
  expect_setequal(names(.test_typst_route_cases), names(routes))

  old_opt <- options(topictable.options = NULL)
  on.exit(options(old_opt), add = TRUE)

  for (route in names(routes)) {
    r <- routes[[route]]
    cs <- .test_typst_route_cases[[route]]
    base_opts <- if (is.null(cs$base)) list() else cs$base

    def_out <- .test_typst_emit(cs$kind, base_opts = base_opts)
    # Explicitly passing the option's default matches the default output byte for byte.
    def_val <- .test_typst_get_nested(topictable_options(), r$path)
    explicit_def_out <- .test_typst_emit(
      cs$kind,
      base_opts = base_opts,
      override = if (route %in% names(base_opts)) list() else stats::setNames(list(def_val), route)
    )
    expect_identical(explicit_def_out, def_out, info = paste("default parity:", route))

    if (!is.null(cs$default_line)) {
      expect_true(cs$default_line %in% def_out, info = paste("default_line:", route))
    }
    if (!is.null(cs$default_absent)) {
      expect_false(any(grepl(cs$default_absent, def_out, fixed = TRUE)), info = paste("default_absent:", route))
    }

    # Every case must declare an exact positive assertion (override_line or override_seq).
    expect_null(cs$override_sub, info = paste("substring assertion disallowed:", route))
    expect_true(
      !is.null(cs$override_line) || !is.null(cs$override_seq),
      info = paste("missing exact positive assertion:", route)
    )

    # Valid non-default value reaches the Typst and differs from default.
    ov_out <- .test_typst_emit(cs$kind, base_opts = base_opts, override = stats::setNames(list(cs$val), route))
    expect_false(identical(ov_out, def_out), info = paste("differs from default:", route))
    if (!is.null(cs$override_line)) {
      expect_true(cs$override_line %in% ov_out, info = paste("override_line:", route))
    }
    if (!is.null(cs$override_seq)) {
      expect_false(.test_has_exact_lines(def_out, cs$override_seq), info = paste("override_seq absent in default:", route))
      expect_true(.test_has_exact_lines(ov_out, cs$override_seq), info = paste("override_seq:", route))
    }
    if (!is.null(cs$override_absent)) {
      expect_false(any(grepl(cs$override_absent, ov_out, fixed = TRUE)), info = paste("override_absent:", route))
    }

    # Invalid value raises the classed error through the emitter entry point.
    err <- expect_error(
      .test_typst_emit(cs$kind, base_opts = base_opts, override = stats::setNames(list(cs$bad), route)),
      class = paste0("topictable_error_", route)
    )
    expect_s3_class(err, paste0("topictable_error_", r$leaf))
    expect_s3_class(err, "topictable_error_options")
    expect_s3_class(err, "topictable_error")
  }
})

test_that("grid_show distinguishes FALSE (stroke: none), NULL (inherit), and TRUE (resolved stroke)", {
  d <- data.frame(x = 1:2, y = c("a", "b"))
  def <- format(topic_table(d))
  inherit <- format(topic_table(d, grid_show = NULL))
  inherit_na <- format(topic_table(d, grid_show = NA))
  shown <- format(topic_table(d, grid = TRUE))
  custom <- format(topic_table(d, grid = TRUE, grid_width = 0.75, grid_color = "grey50", grid_style = "dashed"))

  expect_true("  stroke: none," %in% def)
  expect_false(any(grepl("^  stroke:", inherit)))
  expect_identical(inherit_na, inherit)
  expect_true("  stroke: 0.5pt," %in% shown)
  expect_true("  stroke: (thickness: 0.75pt, paint: rgb(\"#7f7f7fff\"), dash: \"dashed\")," %in% custom)
})

test_that("rule defaults cascade into frame, header, header_column, topic, and grid rules and slot overrides win", {
  d <- .test_typst_fixture()
  out <- format(topic_table(
    d,
    topic_cols = "Part",
    header_cols = 1,
    rule_width = 0.8,
    rule_color = "#333333",
    rule_style = "dashed",
    frame_top_width = 1.5,
    header_rule_style = "solid",
    topic_rule = TRUE,
    grid = TRUE
  ))
  expect_true("    stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\"), dash: \"dashed\")," %in% out)
  expect_true("    table.vline(x: 2 - form, stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\"), dash: \"dashed\"))," %in% out)
  expect_true("      table.hline(stroke: (thickness: 1.5pt, paint: rgb(\"#333333ff\"), dash: \"dashed\"))," %in% out)
  expect_true("      table.hline(stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\")))," %in% out)
  expect_true("    table.hline(stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\"), dash: \"dashed\"))," %in% out)
  expect_true(
    "      cells.push(if start <= form { table.hline(y: number + group, stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\"), dash: \"dashed\")) } else { table.hline(y: number + group, start: start - 1 - form, stroke: (thickness: 0.8pt, paint: rgb(\"#333333ff\"), dash: \"dashed\")) })" %in% out
  )

  # An explicit topic_rule_width overrides root rule_width (even when set to 0.5pt).
  out_explicit <- format(topic_table(
    d,
    topic_cols = "Part",
    rule_width = 0.8,
    rule_color = "#333333",
    rule_style = "dashed",
    topic_rule = TRUE,
    topic_rule_width = 0.5
  ))
  expect_true(
    "      cells.push(if start <= form { table.hline(y: number + group, stroke: (thickness: 0.5pt, paint: rgb(\"#333333ff\"), dash: \"dashed\")) } else { table.hline(y: number + group, start: start - 1 - form, stroke: (thickness: 0.5pt, paint: rgb(\"#333333ff\"), dash: \"dashed\")) })" %in% out_explicit
  )

  # When neither topic_rule_width nor rule_width is set, the topic rule falls back to 0.5pt.
  out_fallback <- format(topic_table(
    d,
    topic_cols = "Part",
    rule_color = "#333333",
    topic_rule = TRUE
  ))
  expect_true(
    "      cells.push(if start <= form { table.hline(y: number + group, stroke: (thickness: 0.5pt, paint: rgb(\"#333333ff\"))) } else { table.hline(y: number + group, start: start - 1 - form, stroke: (thickness: 0.5pt, paint: rgb(\"#333333ff\"))) })" %in% out_fallback
  )
})

test_that("fill_stripe works on topic tables alongside header_column_fill and updates cell allow-lists", {
  d <- .test_typst_fixture()
  out <- format(topic_table(
    d,
    topic_cols = "Part",
    header_cols = 1,
    fill_color = "#ffffff",
    fill_stripe = "#f0f0f0",
    header_column_fill = "#e8eef5",
    topic_heading_fill = "#dce4ed",
    topic_layout = "header"
  ))
  expect_true("    fill: rgb(\"#ffffffff\")," %in% out)
  expect_true("    let stripe = calc.rem(number, 2) == 0" %in% out)
  expect_true("            table.cell(fill: rgb(\"#f0f0f0ff\"), body, ..fields)" %in% out)
  expect_true("          table.cell(fill: rgb(\"#f0f0f0ff\"), cell)" %in% out)
  expect_true("      if not header and fields.all(field => field in (\"body\", \"rowspan\", \"breakable\", \"fill\")) {" %in% out)
  expect_true("        and fields.all(field => field in (\"body\", \"colspan\", \"align\", \"fill\"))) {" %in% out)

  # Plain table with both fill_color and fill_stripe falls back to fill_color on odd rows.
  plain_both <- format(topic_table(d, fill_color = "#ffffff", fill_stripe = "#f0f0f0"))
  expect_true(
    "  fill: (x, y) => if y > 0 and calc.rem(y, 2) == 0 { rgb(\"#f0f0f0ff\") } else { rgb(\"#ffffffff\") }," %in% plain_both
  )
})

test_that("inset combines all (rest) with side overrides cleanly", {
  d <- data.frame(x = 1:2, y = c("a", "b"))
  out <- format(topic_table(d, inset = c(x = 6, top = 2, all = 4)))
  expect_true("  #set table(inset: (x: 6pt, top: 2pt, rest: 4pt))" %in% out)
  hdr_out <- format(topic_table(d, header_inset = c(y = 3, all = 5)))
  expect_true(any(grepl("table.cell(inset: (y: 3pt, rest: 5pt), [*x*])", hdr_out, fixed = TRUE)))
})

test_that("font bold inheritance works for root, header, topic column, and topic heading", {
  d <- .test_typst_fixture()
  # Root font_bold = TRUE with default topic_column_font_bold = FALSE forces regular on topic column values.
  bold_root <- format(topic_table(d, topic_cols = "Part", font_bold = TRUE))
  expect_true("  #set text(weight: \"bold\")" %in% bold_root)
  expect_true("  ([#text(weight: \"regular\")[P1]], [#text(weight: \"regular\")[P2]],)," %in% bold_root)

  # Clearing topic_column_font_bold = NULL inherits root bold without emitting weight: "regular".
  inherit_tc <- format(topic_table(d, topic_cols = "Part", font_bold = TRUE, topic_column_font_bold = NULL))
  expect_true("  ([P1], [P2],)," %in% inherit_tc)

  # Clearing header_font_bold = NULL and topic_heading_font_bold = NULL emits unstyled text.
  plain_hdr <- format(topic_table(d, header_font_bold = NULL))
  expect_true("  table.header(repeat: true, table.hline(), [Part], [Subject], [Param], [Value], table.hline(),)," %in% plain_hdr)

  plain_hdg <- format(topic_table(d, topic_cols = "Part", topic_layout = "header", topic_heading_font_bold = NULL))
  expect_true("      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, line(group, " %in% plain_hdg)
  expect_true("  width: measure(body + topictable-topic-continued).width," %in% plain_hdg)
})

test_that("align_numeric, align_other, and header_column_align yield to explicit topic_table(align = ...)", {
  d <- data.frame(a = c("x", "y"), n = 1:2, m = 3:4)
  out_opts <- format(topic_table(d, header_cols = 1, align_numeric = "center", header_column_align = "right"))
  expect_true("  align: (right, center, center,)," %in% out_opts)

  out_override <- format(topic_table(
    d,
    header_cols = 1,
    align = c(a = "left", m = "right"),
    align_numeric = "center",
    header_column_align = "right"
  ))
  expect_true("  align: (left, center, right,)," %in% out_override)

  out_auto <- format(topic_table(d, align_numeric = NULL, align_other = NULL))
  expect_true("  align: (auto, auto, auto,)," %in% out_auto)
})

test_that("topic_heading_repeating = FALSE disables heading repeat state and marks", {
  d <- .test_typst_fixture()
  out <- format(topic_table(d, topic_cols = "Part", topic_layout = "header", topic_heading_repeating = FALSE))
  expect_true("      cells.push(table.header(level: 2, repeat: false, table.cell(colspan: 4 - form, align: left, line(group, strong(" %in% out)
  expect_false(any(grepl("topictable-topic-line-shown", out, fixed = TRUE)))
})

test_that(".typst_page_member binds scope closure when table-scoped options are set and omits it when unset", {
  d <- data.frame(Part = c("A", "A", "B"), x = 1:3)
  plain_def <- .typst_page_member(.typst_table_parts(topic_table(d)), "m")
  expect_false(any(grepl("let scope\\(body\\)", plain_def)))
  expect_false(any(grepl("scoped-table:", plain_def, fixed = TRUE)))

  plain_font <- .typst_page_member(.typst_table_parts(topic_table(d, font_size = 12)), "m")
  expect_true("  let scope(body) = {" %in% plain_font)
  expect_true("    set text(size: 12pt)" %in% plain_font)
  expect_true("    scope: scope, scoped-table: false," %in% plain_font)
  expect_true("    write: decision => scope(whole)," %in% plain_font)

  topic_scoped <- .typst_page_member(.typst_table_parts(topic_table(d, "Part", font_size = 9, inset = 4, gutter_row = 2)), "m")
  expect_true("  let scope(body) = {" %in% topic_scoped)
  expect_true("    set text(size: 9pt)" %in% topic_scoped)
  expect_true("    set table(inset: 4pt, row-gutter: 2pt)" %in% topic_scoped)
  expect_true("    scope: scope, scoped-table: true," %in% topic_scoped)
  expect_true("    write: decision => scope({" %in% topic_scoped)
  expect_true("    })," %in% topic_scoped)
})

test_that("user text options are escaped via typst_escape and .typst_string", {
  d <- .test_typst_fixture()
  out_plain <- format(topic_table(d, na_text = "*N/A* #1", font_face = "Font \"One\""))
  expect_true("  #set text(font: \"Font \\\"One\\\"\")" %in% out_plain)
  expect_true("    [P1], [], [Tmax], [\\*N\\/A\\* \\#1]," %in% out_plain)

  out_topic <- format(topic_table(
    d,
    topic_cols = c("Part", "Subject"),
    topic_layout = "header",
    topic_labels = TRUE,
    topic_label_sep = " -> ",
    topic_heading_sep = " / ",
    topic_missing_text = "<NA>",
    topic_blank_text = "[empty]"
  ))
  expect_true("  ([Part \\-\\> P1], [Part \\-\\> P2],)," %in% out_topic)
  expect_true("  ([Subject \\-\\> S1], [Subject \\-\\> \\[empty\\]], [Subject \\-\\> \\<NA\\>], [Subject \\-\\> S2],)," %in% out_topic)
  expect_true("        range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([ \\/ ])," %in% out_topic)
})

test_that(".typst_topic_keep_defs uses 1 - (1 - f)^d for outer fill thresholds without a special f = 1 branch", {
  keep2 <- .typst_topic_keep_defs(2L, 2L)
  expect_true("  let min-fill = 0.5" %in% keep2)
  expect_true("    let is-outer = level < 1" %in% keep2)
  expect_true("    let req-fill = if is-outer { 1.0 - calc.pow(1.0 - min-fill, 1 - level) } else { 0.0 }" %in% keep2)
  expect_true(.test_has_exact_lines(
    keep2,
    c(
      "      if g-fits and is-outer and used > 0pt and used + gutter + gh > room + 0.01pt {",
      "        if room <= 0pt or used + 0.01pt < req-fill * room {",
      "          g-fits = false",
      "        }",
      "      }"
    )
  ))
  expect_false(any(grepl("0.000001", keep2, fixed = TRUE)))

  keep3_zero <- .typst_topic_keep_defs(3L, 1L, opts = topictable_options(topic_keep_groups_min_fill = 0))
  expect_true("  let min-fill = 0" %in% keep3_zero)
  expect_true("    let is-outer = level < 2" %in% keep3_zero)
  expect_true("    let req-fill = if is-outer { 1.0 - calc.pow(1.0 - min-fill, 2 - level) } else { 0.0 }" %in% keep3_zero)

  keep3_one <- .typst_topic_keep_defs(3L, 1L, opts = topictable_options(topic_keep_groups_min_fill = 1))
  expect_true("  let min-fill = 1" %in% keep3_one)
  expect_true("    let req-fill = if is-outer { 1.0 - calc.pow(1.0 - min-fill, 2 - level) } else { 0.0 }" %in% keep3_one)
  expect_false(any(grepl("0.000001", keep3_one, fixed = TRUE)))
})

test_that("vertical alignment with NULL horizontal emits the vertical keyword alone (never auto + vertical)", {
  expect_null(.typst_combine_align(NULL, NULL))
  expect_null(.typst_combine_align("auto", NULL))
  expect_identical(.typst_combine_align(NULL, "middle"), "horizon")
  expect_identical(.typst_combine_align("auto", "middle"), "horizon")
  expect_identical(.typst_combine_align(NA_character_, "bottom"), "bottom")
  expect_identical(.typst_combine_align("left", "middle"), "left + horizon")
  expect_identical(.typst_combine_align("right", NULL), "right")

  d <- data.frame(a = c("x", "y"), n = 1:2, m = 3:4)
  out_num_null <- format(topic_table(d, align_numeric = NULL, align_vertical = "middle"))
  expect_true("  align: (left + horizon, horizon, horizon,)," %in% out_num_null)
  expect_false(any(grepl("auto +", out_num_null, fixed = TRUE)))

  out_both_null <- format(topic_table(d, align_numeric = NULL, align_other = NULL, align_vertical = "bottom"))
  expect_true("  align: (bottom, bottom, bottom,)," %in% out_both_null)

  out_hc_null <- format(topic_table(d, header_cols = 1, align_other = NULL, header_column_align_vertical = "middle"))
  expect_true("  align: (horizon, right, right,)," %in% out_hc_null)

  d_topic <- .test_typst_fixture()
  out_tc_v <- format(topic_table(
    d_topic,
    topic_cols = "Part",
    topic_column_align_horizontal = NULL,
    topic_column_align_vertical = "middle"
  ))
  expect_true("    align: (horizon,) * (1 - form) + (left, left, right,)," %in% out_tc_v)
  expect_false(any(grepl("auto +", out_tc_v, fixed = TRUE)))

  out_tc_inherit_v <- format(topic_table(
    d_topic,
    topic_cols = "Part",
    topic_column_align_horizontal = NULL,
    align_vertical = "bottom"
  ))
  expect_true("    align: (bottom,) * (1 - form) + (left + bottom, left + bottom, right + bottom,)," %in% out_tc_inherit_v)

  out_tc_both_null <- format(topic_table(
    d_topic,
    topic_cols = "Part",
    topic_column_align_horizontal = NULL
  ))
  expect_true("    align: (auto,) * (1 - form) + (left, left, right,)," %in% out_tc_both_null)

  out_tc_zero_rows <- format(topic_table(
    d_topic[0, ],
    topic_cols = "Part",
    topic_column_align_horizontal = NULL,
    topic_column_align_vertical = "middle"
  ))
  expect_true("  align: (horizon, left, left, right,)," %in% out_tc_zero_rows)
})

test_that("stripes combine cleanly with heading lines and spanning topic columns", {
  d <- .test_typst_fixture()
  out_unfilled <- format(topic_table(
    d,
    topic_cols = c("Part", "Subject"),
    topic_layout = c("header", "column"),
    fill_color = "#ffffff",
    fill_stripe = "#f0f0f0",
    topic_heading_fill = "#dce4ed"
  ))
  expect_true("    fill: rgb(\"#ffffffff\")," %in% out_unfilled)
  expect_true("      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, fill: rgb(\"#dce4edff\"), line(group, strong(" %in% out_unfilled)
  expect_true("          cells.push(if span > 1 { table.cell(rowspan: span, breakable: false, body) } else { body })" %in% out_unfilled)
  expect_true("          cells.push(if span > 1 { table.cell(rowspan: span, breakable: true, body) } else { body })" %in% out_unfilled)
  expect_true("    let stripe = calc.rem(number, 2) == 0" %in% out_unfilled)
  expect_true("          table.cell(fill: rgb(\"#f0f0f0ff\"), cell)" %in% out_unfilled)
  expect_true("      if not header and fields.all(field => field in (\"body\", \"rowspan\", \"breakable\", \"fill\")) {" %in% out_unfilled)
  expect_true("        and fields.all(field => field in (\"body\", \"colspan\", \"align\", \"fill\"))) {" %in% out_unfilled)

  out_filled <- format(topic_table(
    d,
    topic_cols = c("Part", "Subject"),
    topic_layout = c("header", "column"),
    fill_stripe = "#f0f0f0",
    topic_heading_fill = "#dce4ed",
    topic_column_fill = "#f7f9fc"
  ))
  expect_true("      cells.push(table.header(level: 2, table.cell(colspan: 4 - form, align: left, fill: rgb(\"#dce4edff\"), line(group, strong(" %in% out_filled)
  expect_true("          cells.push(if span > 1 { table.cell(rowspan: span, breakable: false, fill: rgb(\"#f7f9fcff\"), body) } else { table.cell(fill: rgb(\"#f7f9fcff\"), body) })" %in% out_filled)
  expect_true("          table.cell(fill: rgb(\"#f0f0f0ff\"), cell)" %in% out_filled)
})

test_that("every route override and combined option table compiles silently in one Typst document", {
  skip_typst_compile_tests()
  routes <- .test_typst_collect_routes()
  old_opt <- options(topictable.options = NULL)
  on.exit(options(old_opt), add = TRUE)

  blocks <- vector("list", length(routes))
  for (i in seq_along(routes)) {
    route <- names(routes)[[i]]
    cs <- .test_typst_route_cases[[route]]
    base_opts <- if (is.null(cs$base)) list() else cs$base
    ov <- stats::setNames(list(cs$val), route)
    lines <- .test_typst_emit(cs$kind, base_opts = base_opts, override = ov)
    blocks[[i]] <- if (identical(cs$kind, "page")) {
      c(
        lines,
        "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", [",
        topic_table_page_slot(1),
        "])",
        topic_table_page_close(),
        ""
      )
    } else if (identical(cs$kind, "figure")) {
      c(
        "#[",
        lines,
        "#figure(kind: \"quarto-float-tbl\", supplement: \"Table\", caption: [Caption], [",
        "  #table([a])",
        "])",
        "]",
        ""
      )
    } else {
      c("#[", lines, "]", "")
    }
  }

  d <- .test_typst_fixture()
  d3 <- data.frame(
    A = c("A1", "A1", "A1", "A2", "A2"),
    B = c("B1", "B1", "B2", "B1", "B1"),
    C = c("C1", "C2", "C1", "C1", "C2"),
    v = 1:5
  )
  combined_blocks <- list(
    c("#[", format(topic_table(d, align_numeric = NULL, align_vertical = "middle")), "]", ""),
    c("#[", format(topic_table(d, topic_cols = "Part", topic_column_align_horizontal = NULL, topic_column_align_vertical = "middle")), "]", ""),
    c("#[", format(topic_table(d, topic_cols = c("Part", "Subject"), topic_layout = c("header", "column"), fill_stripe = "#f0f0f0", topic_heading_fill = "#dce4ed", topic_column_fill = "#f7f9fc")), "]", ""),
    c("#[", format(topic_table(d3, topic_cols = c("A", "B", "C"), topic_keep_groups_min_fill = 0)), "]", ""),
    c("#[", format(topic_table(d3, topic_cols = c("A", "B", "C"), topic_keep_groups_min_fill = 1)), "]", "")
  )

  doc <- c(
    "#set page(paper: \"us-letter\", margin: 1in)",
    "#set text(size: 9pt)",
    "#show figure: set block(breakable: true)",
    unlist(blocks, use.names = FALSE),
    unlist(combined_blocks, use.names = FALSE)
  )
  compiled <- compile_typst(doc)
  expect_silent_typst_compile(compiled)
})
