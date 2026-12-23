# The parts of the source topic_table() wrote for a table with topic
# columns: the fence around it, the Typst functions (`defs`), the table's
# data (`data`), the function that builds the table (`builder`) and its
# call (`call`).
typst_parts <- function(out) {
  heads <- which(startsWith(out, "#let topictable-topic-heads = "))
  builder <- which(out == "#let topictable-topic-table(form, first, more, head, line, starts: (), mark: topictable-topic-plain, plan: none) = {")
  end <- which(out == "}")
  end <- end[end > builder][[1]]
  list(
    fence = out[c(1, length(out))],
    defs = out[2:(heads - 1)],
    data = out[heads:(builder - 1)],
    builder = out[builder:end],
    call = out[(end + 1):(length(out) - 1)]
  )
}

test_that("what every table with topic columns has is exactly this", {
  expect_identical(
    .typst_topic_shared_defs("(continued)", c("Part", "Sub\"ject\\")),
    c(
      "#let topictable-topic-continued = [ (continued)]",
      "#let topictable-topic-room(width, body, mark) = (",
      "  measure(width: width, body + mark).height <= measure(width: width, body).height + 0.01pt",
      ")",
      "#let topictable-topic-plain(..cell) = cell.pos().last()",
      "#let topictable-topic-word-width(words, cell: false) = if cell { measure(stack(..words)).width } else {",
      "  measure(table(",
      "    columns: 1, inset: 0pt, table.header(table.cell(inset: 0pt)[]), table.cell(inset: 0pt, stack(..words)),",
      "  )).width",
      "}",
      "#let topictable-topic-names = (\"Part\", \"Sub\\\"ject\\\\\",)",
      "#let topictable-topic-guard(body) = {",
      "  [#metadata(none)<topictable-topic-nested>]",
      "  show <topictable-topic-nested>: it => panic(\"topictable: a topic table cannot be placed inside a cell of another topic table\")",
      "  body",
      "}",
      "#let topictable-topic-group-ends(rows, n-topic) = {",
      "  let n = rows.len()",
      "  let next-group = (n,) * n-topic",
      "  let group-ends = (none,) * n",
      "  for i in range(n).rev() {",
      "    group-ends.at(i) = next-group",
      "    let s = rows.at(i).at(0)",
      "    for level in range(s - 1, n-topic) { next-group.at(level) = i }",
      "  }",
      "  group-ends",
      "}"
    )
  )
  # No mark, and no other difference.
  expect_identical(.typst_topic_shared_defs("", "Part")[[1]], "#let topictable-topic-continued = []")
  expect_identical(.typst_topic_shared_defs("", "Part")[c(2:10, 12:27)], .typst_topic_shared_defs("(continued)", "Part")[c(2:10, 12:27)])
  expect_identical(.typst_topic_shared_defs("", "Part")[[11]], "#let topictable-topic-names = (\"Part\",)")
})

test_that("the Typst functions of a topic column shown as a column are exactly these", {
  expect_identical(
    .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("([P1],)", "()")),
    c(
      "#let topictable-topic-where = \"\"",
      "#let topictable-topic-words = (",
      "  ([P1], [P2],),",
      "  ([S1],),",
      ")",
      "#let topictable-topic-repeats = (",
      "  ([P1],),",
      "  (),",
      ")",
      "#let topictable-topic-row(id, row) = [#metadata((table: id, row: row))<topictable-topic-row>]",
      "#let topictable-topic-mark(id, row, cell) = {",
      "  let marker = place(top + left, topictable-topic-row(id, row))",
      "  if cell.func() == table.cell {",
      "    let fields = cell.fields()",
      "    let body = fields.remove(\"body\")",
      "    table.cell(marker + body, ..fields)",
      "  } else {",
      "    marker + cell",
      "  }",
      "}",
      "#let topictable-topic-starts(id, rows) = {",
      "  let places = (none,) * rows",
      "  for marker in query(selector(<topictable-topic-row>).after(here())) {",
      "    let value = marker.value",
      "    if type(value) != dictionary or value.at(\"table\", default: none) != id { continue }",
      "    if places.at(value.row - 1) == none { places.at(value.row - 1) = marker.location().position() }",
      "  }",
      "  range(rows).map(row => {",
      "    let place = places.at(row)",
      "    let above = if row > 0 { places.at(row - 1) }",
      "    place != none and (above == none or place.page != above.page or place.y < above.y or place.x != above.x)",
      "  })",
      "}",
      "#let topictable-topic-margin(side, width, height) = {",
      "  let margin = page.margin",
      "  if type(margin) == dictionary {",
      "    let axis = if side in (\"left\", \"right\") { \"x\" } else { \"y\" }",
      "    let other = if side == \"left\" { \"inside\" } else if side == \"right\" { \"outside\" } else { none }",
      "    let fallback = margin.at(axis, default: margin.at(\"rest\", default: auto))",
      "    margin = margin.at(side, default: if other == none { fallback } else { margin.at(other, default: fallback) })",
      "  }",
      "  if margin == auto {",
      "    let known = (width, height).filter(d => d != auto)",
      "    margin = if known.len() == 0 { 0pt } else { 2.5 / 21 * calc.min(..known) }",
      "  }",
      "  let margin = 0% + margin",
      "  let of = if side in (\"left\", \"right\") { width } else { height }",
      "  margin.ratio * (if of == auto { 0pt } else { of }) + margin.length.to-absolute()",
      "}",
      "#let topictable-topic-fits(level, body) = place(top + left, layout(size => context {",
      "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
      "  if height != auto {",
      "    let inset = table.inset",
      "    if type(inset) == dictionary { inset = inset.at(\"bottom\", default: inset.at(\"y\", default: inset.at(\"rest\", default: 0pt))) }",
      "    if type(inset) not in (length, relative, ratio) { inset = 0pt }",
      "    let room = (height - topictable-topic-margin(\"bottom\", width, height) - (0% + inset).length.to-absolute()",
      "      - here().position().y)",
      "    let needed = measure(width: size.width, body).height",
      "    assert(needed <= room + 0.01pt, message: \"topictable: \" + topictable-topic-where + \"a value of the topic column \"",
      "      + repr(topictable-topic-names.at(level - 1)) + \" is too tall for the page. A topic value is kept in one piece:\"",
      "      + \" this one needs \" + repr(needed) + \" and the page has \" + repr(room) + \" for it. Shorten it, give the table\"",
      "      + \" more width, or put topic columns in the heading line (the topic_layout argument).\")",
      "  }",
      "}))",
      "#let topictable-topic-claim(level, body) = stack(body, context block(",
      "  width: measure(stack(..topictable-topic-repeats.at(level - 1).map(value => value + topictable-topic-continued))).width,",
      "  height: 0pt,",
      "))",
      "#let topictable-topic-head(level, body, claim: false) = if claim { topictable-topic-claim(level, body) } else { body }",
      "#let topictable-topic-first(row, level, body) = block(breakable: false, {",
      "  set text(hyphenate: false)",
      "  topictable-topic-fits(level, body)",
      "  body",
      "})",
      "#let topictable-topic-more(row, level, body, flow: true) = block(breakable: false, {",
      "  set text(hyphenate: false)",
      "  place(top + left, pdf.artifact(layout(size => {",
      "    body",
      "    if topictable-topic-room(size.width, body, topictable-topic-continued) { topictable-topic-continued }",
      "  })))",
      "  topictable-topic-fits(level, body)",
      "  if flow { hide(body) }",
      "})"
    )
  )
  # A caption names the table in the messages; nothing else changes.
  named <- .typst_topic_column_defs("([P1],)", "()", caption = "Listing \"one\"")
  plain <- .typst_topic_column_defs("([P1],)", "()")
  expect_identical(named[[1]], "#let topictable-topic-where = \"in the table \\\"Listing \\\"one\\\"\\\", \"")
  expect_identical(plain[[1]], "#let topictable-topic-where = \"\"")
  expect_identical(named[-1], plain[-1])
})

test_that("the table-level narrow-column check checks column-level topic columns in column order", {
  expect_identical(
    .typst_topic_narrow_defs(),
    c(
      "#let topictable-topic-narrow(form, avail, head, line) = {",
      "  let n-topic = topictable-topic-names.len()",
      "  if form >= n-topic { return none }",
      "  let whole = topictable-topic-table(",
      "    form, topictable-topic-plain, topictable-topic-plain, head, line,",
      "  )",
      "  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }",
      "  let cells = topictable-topic-cells(whole)",
      "  let probe(col) = {",
      "    let row = range(count).map(c => table.cell(inset: 0pt, if c == col { layout(s => block(width: 0pt, height: s.width)) } else { [] }))",
      "    if cells != none {",
      "      table(",
      "        columns: whole.columns,",
      "        ..cells.head,",
      "        ..if cells.lines.len() > 0 { (table.cell(colspan: count, block(height: 0pt, stack(..cells.lines))),) },",
      "        ..cells.columns.map(c => block(height: 0pt, stack(..c))),",
      "        ..row,",
      "      )",
      "    } else {",
      "      table(columns: whole.columns, ..whole.children, ..row)",
      "    }",
      "  }",
      "  let base = measure(width: avail, probe(-1)).height",
      "  let col-widths = range(count).map(c => calc.max(0pt, measure(width: avail, probe(c)).height - base))",
      "  let zero-row = range(count).map(_ => table.cell(inset: 0pt)[])",
      "  for level in range(form, n-topic) {",
      "    let col = level - form",
      "    let _ = measure(width: avail, table(",
      "      columns: col-widths,",
      "      table.header(..zero-row),",
      "      ..if form > 0 { (table.cell(colspan: count, inset: 0pt)[],) },",
      "      ..range(count).map(c => if c == col {",
      "        set text(hyphenate: false)",
      "        layout(size => {",
      "          let needed = topictable-topic-word-width(topictable-topic-words.at(level), cell: true)",
      "          assert(needed <= size.width + 0.01pt, message: \"topictable: \" + topictable-topic-where + \"the topic column \"",
      "            + repr(topictable-topic-names.at(level)) + \" is narrower than the longest word of its values, which needs \"",
      "            + repr(needed) + \" \" + if size.width > 0pt { \"of \" + repr(size.width) } else {",
      "              \"where the other columns already take the table's whole width\"",
      "            } + \". Shorten it, give the table more width, or put topic columns in the heading line (the\"",
      "            + \" topic_layout argument).\")",
      "        })",
      "      } else {",
      "        table.cell(inset: 0pt)[]",
      "      }),",
      "    ))",
      "  }",
      "  (whole: whole, cells: cells, col-widths: col-widths)",
      "}"
    )
  )
})

test_that("the Typst functions of the heading line's mark are exactly these", {
  expect_identical(
    .typst_topic_line_defs(),
    c(
      "#let topictable-topic-line-shown = state(\"topictable-topic-line-shown\", ())",
      "#let topictable-topic-line-claim(group, body) = stack(body, context block(",
      "  width: measure(body + strong(topictable-topic-continued)).width,",
      "  height: 0pt,",
      "))",
      "#let topictable-topic-line(id, group, body, claim: false) = {",
      "  let flow = if claim { topictable-topic-line-claim(group, body) } else { body }",
      "  context if (id, group) in topictable-topic-line-shown.get() {",
      "    place(top + left, pdf.artifact(layout(size => {",
      "      body",
      "      if topictable-topic-room(size.width, body, strong(topictable-topic-continued)) {",
      "        strong(topictable-topic-continued)",
      "      }",
      "    })))",
      "    hide(flow)",
      "  } else {",
      "    flow",
      "  }",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id) + ((id, group),))",
      "}"
    )
  )
  # The table removes its own entry after its last row.
  expect_identical(
    .typst_topic_line_done(),
    "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))"
  )
})

test_that("the Typst functions that measure a table's width from its cells are exactly these", {
  expect_identical(
    .typst_topic_width_defs(),
    c(
      "#let topictable-topic-cells(whole) = {",
      "  let count = if type(whole.columns) == int { whole.columns } else { whole.columns.len() }",
      "  let head = ()",
      "  let columns = range(count).map(column => ())",
      "  let lines = ()",
      "  let busy = (0,) * count",
      "  let column = 0",
      "  for child in whole.children {",
      "    let header = child.func() == table.header",
      "    if header and child.at(\"level\", default: 1) == 1 {",
      "      head.push(child)",
      "      continue",
      "    }",
      "    for cell in if header { child.children } else { (child,) } {",
      "      if cell.func() in (table.hline, table.vline) { continue }",
      "      let fields = if cell.func() == table.cell { cell.fields().keys() } else { (\"body\",) }",
      "      if not header and fields.all(field => field in (\"body\", \"rowspan\", \"breakable\")) {",
      "        while busy.at(column) > 0 {",
      "          busy.at(column) -= 1",
      "          column = calc.rem(column + 1, count)",
      "        }",
      "        columns.at(column).push(if cell.func() == table.cell { cell.body } else { cell })",
      "        busy.at(column) = cell.at(\"rowspan\", default: 1) - 1",
      "        column = calc.rem(column + 1, count)",
      "      } else if (header and cell.at(\"colspan\", default: 1) == count",
      "        and fields.all(field => field in (\"body\", \"colspan\", \"align\"))) {",
      "        lines.push(cell.body)",
      "      } else {",
      "        return none",
      "      }",
      "    }",
      "  }",
      "  (head: head, columns: columns, lines: lines)",
      "}",
      "#let topictable-topic-width(whole) = {",
      "  let cells = topictable-topic-cells(whole)",
      "  if cells == none { return measure(whole).width }",
      "  measure(table(",
      "    columns: whole.columns,",
      "    ..cells.head,",
      "    ..if cells.lines.len() > 0 { (table.cell(colspan: cells.columns.len(), stack(..cells.lines)),) },",
      "    ..cells.columns.map(column => stack(..column)),",
      "  )).width",
      "}"
    )
  )
})

test_that("the function that builds a table in a form is written with the table's columns", {
  # Two topic columns; three data columns, the first of which labels its
  # rows, with widths and alignments of their own.
  expect_identical(
    .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]")),
    c(
      "#let topictable-topic-table(form, first, more, head, line, starts: (), mark: topictable-topic-plain, plan: none) = {",
      "  let n = topictable-topic-rows.len()",
      "  let group-ends = topictable-topic-group-ends(topictable-topic-rows, 2)",
      "  let next-start = (n,) * n",
      "  let next-p = n",
      "  for i in range(n).rev() {",
      "    next-start.at(i) = next-p",
      "    if starts.at(i, default: false) { next-p = i }",
      "  }",
      "  let mid-at = (-1,) * 2",
      "  let tail-at = (-1,) * 2",
      "  let cells = ()",
      "  let group = 0",
      "  for (number, row) in topictable-topic-rows.enumerate(start: 1) {",
      "    let (start, topics, data) = row",
      "    if start <= form {",
      "      group += 1",
      "      cells.push(table.header(level: 2, table.cell(colspan: 5 - form, align: left, line(group, strong(",
      "        range(form).map(level => topictable-topic-pieces.at(level).at(topics.at(level))).join([, ]),",
      "      )))))",
      "    }",
      "    let i = number - 1",
      "    let page-start = starts.at(i, default: false)",
      "    for level in range(form, 2) {",
      "      let g-end = group-ends.at(i).at(level)",
      "      let ns = next-start.at(i)",
      "      if start <= level + 1 {",
      "        mid-at.at(level) = -1",
      "        let value = topictable-topic-values.at(level).at(topics.at(level))",
      "        let body = first(number, level + 1, value)",
      "        let keep-group = plan != none and plan.fits.at(level).at(i)",
      "        let h-end = if plan != none { plan.head-ends.at(level).at(i) }",
      "        let t-start = if plan != none { plan.tail-starts.at(level).at(i) }",
      "        tail-at.at(level) = if not keep-group and t-start != none { t-start } else { -1 }",
      "        if keep-group {",
      "          let span = calc.min(g-end, ns) - i",
      "          cells.push(if span > 1 { table.cell(rowspan: span, breakable: false, body) } else { body })",
      "        } else if h-end != none {",
      "          let span-end = calc.min(h-end, ns)",
      "          let span = span-end - i",
      "          let cont = span-end == h-end and not starts.at(h-end, default: false)",
      "          if cont and h-end != tail-at.at(level) { mid-at.at(level) = h-end }",
      "          cells.push(if cont {",
      "            table.cell(rowspan: span, breakable: false, stroke: (bottom: none), body)",
      "          } else if span > 1 {",
      "            table.cell(rowspan: span, breakable: false, body)",
      "          } else {",
      "            body",
      "          })",
      "        } else if t-start != none {",
      "          let span-end = calc.min(t-start, ns)",
      "          let span = span-end - i",
      "          let cont = span-end == t-start and not starts.at(t-start, default: false)",
      "          cells.push(if cont {",
      "            table.cell(rowspan: span, breakable: true, stroke: (bottom: none), body)",
      "          } else if span > 1 {",
      "            table.cell(rowspan: span, breakable: true, body)",
      "          } else {",
      "            body",
      "          })",
      "        } else {",
      "          let span = calc.min(g-end, ns) - i",
      "          cells.push(if span > 1 { table.cell(rowspan: span, breakable: true, body) } else { body })",
      "        }",
      "      } else if page-start {",
      "        mid-at.at(level) = -1",
      "        let value = topictable-topic-values.at(level).at(topics.at(level))",
      "        let ts = tail-at.at(level)",
      "        let piece-end = calc.min(g-end, ns)",
      "        let piece-span = piece-end - i",
      "        let in-flow = plan == none or plan.cum-h.at(piece-end) - plan.cum-h.at(i) + (piece-span - 1) * plan.gutter < plan.val-h.at(level).at(topics.at(level)) + 0.01pt",
      "        let body = if in-flow { more(number, level + 1, value) } else { more(number, level + 1, value, flow: false) }",
      "        if ts == i {",
      "          tail-at.at(level) = -1",
      "          cells.push(if piece-span > 1 { table.cell(rowspan: piece-span, breakable: false, body) } else { body })",
      "        } else if ts > i and ts < piece-end {",
      "          cells.push(table.cell(rowspan: ts - i, breakable: true, stroke: (bottom: none), body))",
      "        } else {",
      "          cells.push(if piece-span > 1 { table.cell(rowspan: piece-span, breakable: true, body) } else { body })",
      "        }",
      "      } else if i == tail-at.at(level) {",
      "        mid-at.at(level) = -1",
      "        tail-at.at(level) = -1",
      "        let span = calc.min(g-end, ns) - i",
      "        cells.push(table.cell(rowspan: span, breakable: false, stroke: (top: none), []))",
      "      } else if i == mid-at.at(level) {",
      "        mid-at.at(level) = -1",
      "        let ts = tail-at.at(level)",
      "        let lim = if ts > i { calc.min(ts, ns) } else { calc.min(g-end, ns) }",
      "        let span = lim - i",
      "        let cont = ts > i and lim == ts and not starts.at(ts, default: false)",
      "        cells.push(if cont {",
      "          table.cell(rowspan: span, breakable: true, stroke: (top: none, bottom: none), [])",
      "        } else {",
      "          table.cell(rowspan: span, breakable: true, stroke: (top: none), [])",
      "        })",
      "      }",
      "    }",
      "    for (j, cell) in data.enumerate() {",
      "      cells.push(if j == 0 and form < 2 { mark(number, cell) } else { cell })",
      "    }",
      "  }",
      "  table(",
      "    columns: (auto,) * (2 - form) + (3cm, auto, 2fr,),",
      "    align: (left,) * (2 - form) + (left, center, right,),",
      "    stroke: none,",
      "    table.vline(x: 3 - form),",
      "    table.header(",
      "      repeat: true,",
      "      table.hline(),",
      "      ..range(form, 2).map(level => head(level + 1, topictable-topic-heads.at(level))),",
      "      [*Parameter*], [*n*], [*Value*],",
      "      table.hline(),",
      "    ),",
      "    ..cells,",
      "    table.hline(),",
      "  )",
      "}"
    )
  )
  # No row-header column: no vertical rule, and nothing else differs.
  with_rule <- .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]"))
  expect_identical(
    .typst_topic_builder(2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 0L, c("[*Parameter*]", "[*n*]", "[*Value*]")),
    with_rule[with_rule != "    table.vline(x: 3 - form),"]
  )
  # Every column a topic column: no data track, alignment or header cell;
  # the innermost topic column keeps one cell per row to carry the marker.
  only_topics <- .typst_topic_builder(2L, "(auto,) * 0", character(0), 0L, character(0))
  expect_identical(
    only_topics[c(18, 99:101, 103:112)],
    c(
      "      cells.push(table.header(level: 2, table.cell(colspan: 2 - form, align: left, line(group, strong(",
      "    let inner = topictable-topic-values.at(1).at(topics.at(1))",
      "    let body = if start <= 2 { first(number, 2, inner) } else if page-start { more(number, 2, inner) } else { [] }",
      "    cells.push(mark(number, body))",
      "  table(",
      "    columns: (auto,) * (2 - form) + (auto,) * 0,",
      "    align: (left,) * (2 - form) + (),",
      "    stroke: none,",
      "    table.header(",
      "      repeat: true,",
      "      table.hline(),",
      "      ..range(form, 2).map(level => head(level + 1, topictable-topic-heads.at(level))),",
      "      table.hline(),",
      "    ),"
    )
  )
})

test_that("the builder emits horizontal rules between topic groups only when topic_rules is TRUE", {
  without <- .typst_topic_builder(
    2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]")
  )
  expect_identical(
    .typst_topic_builder(
      2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]"),
      topic_rules = FALSE
    ),
    without
  )
  with_rules <- .typst_topic_builder(
    2L, "(3cm, auto, 2fr,)", c("left", "center", "right"), 1L, c("[*Parameter*]", "[*n*]", "[*Value*]"),
    topic_rules = TRUE
  )
  expect_identical(
    with_rules,
    c(
      without[1:15],
      "    if number > 1 and start <= 2 {",
      "      cells.push(if start <= form { table.hline(y: number + group, stroke: 0.5pt) } else { table.hline(y: number + group, start: start - 1 - form, stroke: 0.5pt) })",
      "    }",
      without[16:length(without)]
    )
  )
  d <- data.frame(
    part = c("P1", "P1", "P1", "P2"),
    subject = c("S1", "S1", "S2", "S1"),
    value = 1:4
  )
  default_out <- typst_block_lines(topic_table(d, topic_cols = c("part", "subject")))
  expect_identical(
    typst_block_lines(topic_table(d, topic_cols = c("part", "subject"), topic_rule = FALSE)),
    default_out
  )
  rules_parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = c("part", "subject"), topic_rule = TRUE)))
  default_parts <- typst_parts(default_out)
  expect_identical(rules_parts$defs, default_parts$defs)
  expect_identical(rules_parts$data, default_parts$data)
  expect_identical(rules_parts$call, default_parts$call)
  expect_identical(
    rules_parts$builder,
    .typst_topic_builder(2L, "(auto,) * 1", "right", 0L, "[*value*]", topic_rules = TRUE)
  )
  # Without topic columns, topic_rule = TRUE leaves the plain table unchanged.
  expect_identical(
    typst_block_lines(topic_table(d, topic_rule = TRUE)),
    typst_block_lines(topic_table(d))
  )
})

test_that("the call of a table tells it its rows, measures it for its marks, and says which form it has", {
  # Topic columns and a heading line, with a mark, in a table that asks for
  # room: measured with the functions that only ask for the room, then told
  # which rows start a page, planned for keep-together, and written with the
  # real ones.
  expect_identical(
    .typst_topic_call(1L, 3L, marked_lines = TRUE, asks = TRUE, rows = 12L, asked = c("header", "column", "column"), caption = "Listing 1"),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 12)",
      "  let claim = topictable-topic-width(topictable-topic-table(",
      "    1,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-claim,",
      "    topictable-topic-line-claim,",
      "  )) <= size.width",
      "  let cols = topictable-topic-narrow(1, size.width, topictable-topic-head.with(claim: claim), if claim { topictable-topic-line-claim } else { topictable-topic-plain })",
      "  let plan = topictable-topic-plan(1, size.width, cols, if claim { topictable-topic-line-claim } else { topictable-topic-plain })",
      "  [#metadata((caption: \"Listing 1\", asked: (\"header\", \"column\", \"column\",), heading: topictable-topic-names.slice(0, 1), columns: topictable-topic-names.slice(1)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    1,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head.with(claim: claim),",
      "    topictable-topic-line.with(id, claim: claim),",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "    plan: plan,",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}))"
    )
  )
  # Every topic column a column, in a table that asks for no room: needs
  # layout(size => ...) for the narrow-column check and keep-together planning.
  expect_identical(
    .typst_topic_call(0L, 2L, marked_lines = TRUE, asks = FALSE, rows = 7L, asked = c("column", "column")),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 7)",
      "  let cols = topictable-topic-narrow(0, size.width, topictable-topic-head, topictable-topic-plain)",
      "  let plan = topictable-topic-plan(0, size.width, cols, topictable-topic-plain)",
      "  [#metadata((caption: none, asked: (\"column\", \"column\",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    0,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head,",
      "    topictable-topic-plain,",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "    plan: plan,",
      "  )",
      "}))"
    )
  )
  # With topic_keep = FALSE, the narrow-column check still runs in layout,
  # while no keep-together plan is computed or passed.
  expect_identical(
    .typst_topic_call(0L, 2L, marked_lines = TRUE, asks = FALSE, rows = 7L, asked = c("column", "column"), topic_keep = FALSE),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 7)",
      "  let cols = topictable-topic-narrow(0, size.width, topictable-topic-head, topictable-topic-plain)",
      "  [#metadata((caption: none, asked: (\"column\", \"column\",), heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    0,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head,",
      "    topictable-topic-plain,",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "  )",
      "}))"
    )
  )
  # Every topic column in the heading line: no rows to be told about. The
  # context names the table for its marked lines' entry in their state.
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = TRUE, asks = TRUE, rows = 7L, asked = c("header", "header")),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let id = here()",
      "  let claim = topictable-topic-width(topictable-topic-table(",
      "    2,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-line-claim,",
      "  )) <= size.width",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: topictable-topic-names.slice(0, 2), columns: topictable-topic-names.slice(2)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    2,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-line.with(id, claim: claim),",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}))"
    )
  )
  # And without a mark, or without asking: the table as it is.
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = FALSE, asks = FALSE, rows = 7L, asked = c("header", "header")),
    c(
      "#topictable-topic-guard({",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: topictable-topic-names.slice(0, 2), columns: topictable-topic-names.slice(2)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    2,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "  )",
      "})"
    )
  )
  expect_identical(
    .typst_topic_call(2L, 2L, marked_lines = TRUE, asks = FALSE, rows = 7L, asked = c("header", "header")),
    c(
      "#topictable-topic-guard(context {",
      "  let id = here()",
      "  [#metadata((caption: none, asked: (\"header\", \"header\",), heading: topictable-topic-names.slice(0, 2), columns: topictable-topic-names.slice(2)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    2,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-line.with(id),",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "})"
    )
  )
})

test_that("a table says what it is and which form it has in one element of metadata", {
  expect_identical(
    .typst_topic_record("1", c("header", "column"), "A \"quoted\" \\ caption"),
    paste0(
      "  [#metadata((caption: \"A \\\"quoted\\\" \\\\ caption\", asked: (\"header\", \"column\",),",
      " heading: topictable-topic-names.slice(0, 1), columns: topictable-topic-names.slice(1)))<topictable-topic-form>]"
    )
  )
  # No caption.
  expect_identical(
    .typst_topic_record("0", "column"),
    paste0(
      "  [#metadata((caption: none, asked: (\"column\",),",
      " heading: topictable-topic-names.slice(0, 0), columns: topictable-topic-names.slice(0)))<topictable-topic-form>]"
    )
  )
})

test_that(".typst_array writes items as a Typst array, and none as an empty one", {
  expect_identical(.typst_array(c("[a]", "[b]")), "([a], [b],)")
  expect_identical(.typst_array("left"), "(left,)")
  # Each item, also where two are the same.
  expect_identical(.typst_array(c(0L, 0L, 3L)), "(0, 0, 3,)")
  expect_identical(.typst_array(character(0)), "()")
})

test_that(".typst_topic_distinct gives a column's values once, and each row's place among them", {
  expect_identical(
    .typst_topic_distinct(c("S1", "S1", "S2", "S1"), c(FALSE, FALSE, FALSE, FALSE)),
    list(index = c(0L, 0L, 1L, 0L), text = c("S1", "S2"), missing = c(FALSE, FALSE))
  )
  # A missing value and an empty one are shown the same in a cell, and are
  # two values.
  expect_identical(
    .typst_topic_distinct(c("", "", "S1", ""), c(TRUE, FALSE, FALSE, TRUE)),
    list(index = c(0L, 1L, 2L, 0L), text = c("", "", "S1"), missing = c(TRUE, FALSE, FALSE))
  )
  expect_identical(.typst_topic_distinct(character(0), logical(0)), list(index = integer(0), text = character(0), missing = logical(0)))
})

test_that(".typst_topic_pieces writes a value with nothing to show as (blank), or (missing)", {
  expect_identical(.typst_topic_pieces("Part", c("A", "", " ", " "), labels = FALSE), c("A", "(blank)", "(blank)", "(blank)"))
  expect_identical(
    .typst_topic_pieces("Part", c("A", "", ""), labels = TRUE, missing = c(FALSE, FALSE, TRUE)),
    c("Part: A", "Part: (blank)", "Part: (missing)")
  )
  expect_identical(.typst_topic_pieces("Part", character(0), labels = TRUE), character(0))
})

test_that(".typst_topic_data writes the header cells, the distinct values and the rows", {
  expect_identical(
    .typst_topic_data(
      heads = c("[*Part*]", "[*Subject*]"),
      values = c("()", "([S1], [S2],)"),
      pieces = c("([Part: A],)", "()"),
      start = c(1L, 3L, 2L),
      index = matrix(c(0L, 0L, 0L, 0L, 0L, 1L), nrow = 3),
      cells = c("([1], [a],)", "([2], [b],)", "()")
    ),
    c(
      "#let topictable-topic-heads = ([*Part*], [*Subject*],)",
      "#let topictable-topic-values = (",
      "  (),",
      "  ([S1], [S2],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([Part: A],),",
      "  (),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0,), ([1], [a],)),",
      "  (3, (0, 0,), ([2], [b],)),",
      "  (2, (0, 1,), ()),",
      ")"
    )
  )
})

test_that(".typst_topic_words lists each word once, splitting where Typst can break a line", {
  expect_identical(.typst_topic_words(c("S 1", "S 1", "S2")), "([S], [1], [S2],)")
  expect_identical(.typst_topic_words("(more to\tcome)"), "([(more], [to], [come)],)")
  # A no-break space keeps its words together, as it does in Typst.
  expect_identical(.typst_topic_words("10 mg fasted"), "([10 mg], [fasted],)")
  # No words at all (no texts, or only empty ones): an empty array.
  expect_identical(.typst_topic_words(character(0)), "()")
  expect_identical(.typst_topic_words(c("", " ")), "()")
})

test_that(".typst_styled_words and .typst_header_words list each word once, styled", {
  bold_font <- topictable_options_font(bold = TRUE)
  expect_identical(
    .typst_styled_words(c("Dose group", "Dose"), bold_font, bold_shorthand = TRUE),
    "([*Dose*], [*group*],)"
  )
  # No words at all: an empty array, as for a column named only with spaces.
  expect_identical(.typst_styled_words(c("", " "), bold_font, bold_shorthand = TRUE), "()")
  expect_identical(.typst_header_words(c("Dose group", " ")), c("([*Dose*], [*group*],)", "()"))
})

test_that(".typst_topic_repeat_values gives the values of the cells that can show a marked repeat", {
  # Of S1 (three rows), S2 (one row) and S3 (two rows), the rows after a
  # group's first hold S1 and S3.
  expect_identical(
    .typst_topic_repeat_values(c("S1", "S1", "S1", "S2", "S3", "S3"), c(TRUE, FALSE, FALSE, TRUE, TRUE, FALSE)),
    c("S1", "S3")
  )
  # A value with nothing to show has no line for a mark: empty, spaces, or
  # a no-break space.
  expect_identical(
    .typst_topic_repeat_values(c("", "", " ", " ", " ", " ", "x", "x"), rep(c(TRUE, FALSE), 4)),
    "x"
  )
  # No row after a group's first, and no row at all.
  expect_identical(.typst_topic_repeat_values(c("S1", "S2"), c(TRUE, TRUE)), character(0))
  expect_identical(.typst_topic_repeat_values(character(0), logical(0)), character(0))
})

test_that(".typst_content_array writes each text once, and no text as an empty array", {
  expect_identical(.typst_content_array(c("S 1", "S2", "S 1")), "([S 1], [S2],)")
  expect_identical(.typst_content_array("S1"), "([S1],)")
  # An empty text is a text.
  expect_identical(.typst_content_array(""), "([],)")
  expect_identical(.typst_content_array(character(0)), "()")
})

test_that("topic_table writes a table with topic columns as its functions, its data, its builder and its call", {
  d <- data.frame(
    subject = c("S1", "S1", "S1", "S1", "S2"),
    analyte = c("X", "X", "X", "Y", "X"),
    time    = c(0, 1, 2, 0, 0),
    value   = c(1.5, 2.5, 3.5, 4.5, 5.5)
  )
  out <- typst_block_lines(topic_table(d, topic_cols = c("subject", "analyte")))
  parts <- typst_parts(out)
  expect_identical(parts$fence, c("```{=typst}", "```"))
  # Both columns have a group of more than one row: the values that can be
  # repeated are S1, and X (in its group of three rows). The table has a
  # mark and such values, so it asks for room for the marks.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", c("subject", "analyte")),
      .typst_topic_column_defs(c("([S1], [S2],)", "([X], [Y],)"), c("([S1],)", "([X],)")),
      .typst_topic_width_defs()
    )
  )
  # A row has the level of the outermost topic column whose group it starts
  # (3 for none of the two), the places of its topic values among their
  # column's distinct values, and its data cells. Subject S1 has four rows
  # and S2 one; analyte X of S1 has three, then Y and X one each.
  expect_identical(
    parts$data,
    c(
      "#let topictable-topic-heads = ([*subject*], [*analyte*],)",
      "#let topictable-topic-values = (",
      "  ([S1], [S2],),",
      "  ([X], [Y],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  (),",
      "  (),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0,), ([0], [1.5],)),",
      "  (3, (0, 0,), ([1], [2.5],)),",
      "  (3, (0, 0,), ([2], [3.5],)),",
      "  (2, (0, 1,), ([0], [4.5],)),",
      "  (1, (1, 0,), ([0], [5.5],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(2L, "(auto,) * 2", c("right", "right"), 0L, c("[*time*]", "[*value*]")))
  expect_identical(
    parts$call,
    c(
      .typst_topic_narrow_defs(),
      .typst_topic_keep_defs(2L, 2L),
      .typst_topic_call(0L, 2L, marked_lines = FALSE, asks = TRUE, rows = 5L, asked = c("column", "column"))
    )
  )
  # "column" is the default layout, and it does not read the topic labels:
  # the column header names each topic column.
  expect_identical(
    typst_block_lines(topic_table(d, topic_cols = c("subject", "analyte"), topic_layout = "column", topic_labels = TRUE)),
    out
  )
})

test_that("topic_table writes the column topic layout for one row, no rows, a missing value, and only topic columns", {
  # One row: no cell can be repeated, so the table asks for no room (width
  # defs are still emitted for `topictable-topic-cells` used by the plan).
  one <- typst_parts(typst_block_lines(topic_table(data.frame(subject = "S1", value = 1), topic_cols = "subject")))
  expect_identical(
    one$defs,
    c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("([S1],)", "()"), .typst_topic_width_defs())
  )
  expect_identical(one$data[c(3, 9)], c("  ([S1],),", "  (1, (0,), ([1],)),"))
  expect_identical(
    one$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 1L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 1L, asked = "column"))
  )
  # Without rows there is no group to show, so the table is a plain one.
  none <- typst_block_lines(topic_table(data.frame(subject = character(0), value = numeric(0)), topic_cols = "subject"))
  expect_identical(
    none,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 2,",
      "  align: (left, right,),",
      "  stroke: none,",
      "  table.header(repeat: true, table.hline(), [*subject*], [*value*], table.hline(),),",
      "  table.hline(),",
      ")",
      "```"
    )
  )
  # A missing value is an empty cell, in a group of its own. Its repeat is
  # as empty, so the table has no mark to ask room for.
  missing_value <- typst_parts(typst_block_lines(
    topic_table(data.frame(subject = c(NA, NA), value = 1:2), topic_cols = "subject")
  ))
  expect_identical(
    missing_value$defs,
    c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("()", "()"), .typst_topic_width_defs())
  )
  expect_identical(missing_value$data[c(3, 9:10)], c("  ([],),", "  (1, (0,), ([1],)),", "  (2, (0,), ([2],)),"))
  expect_identical(
    missing_value$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 1L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 2L, asked = "column"))
  )
  # Every column a topic column: rows without data cells.
  only_topics <- typst_parts(typst_block_lines(
    topic_table(data.frame(part = c("A", "A"), subject = c("S1", "S2")), topic_cols = c("part", "subject"))
  ))
  expect_identical(only_topics$data[11:12], c("  (1, (0, 0,), ()),", "  (2, (0, 1,), ()),"))
  expect_identical(only_topics$builder, .typst_topic_builder(2L, "(auto,) * 0", character(0), 0L, character(0)))
  expect_identical(
    only_topics$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(2L, 0L), .typst_topic_call(0L, 2L, marked_lines = FALSE, asks = TRUE, rows = 2L, asked = c("column", "column")))
  )
})

test_that("topic_table marks a repeated value in a topic column: by default, with another mark, with none", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  default <- typst_block_lines(topic_table(d, topic_cols = "subject"))
  parts <- typst_parts(default)
  # The mark, and the value that can be repeated, which a table with room
  # for it is wide enough for with the mark.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", "subject"),
      .typst_topic_column_defs("([S1], [S2],)", "([S1],)"),
      .typst_topic_width_defs()
    )
  )
  expect_identical(
    parts$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 1L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = TRUE, rows = 3L, asked = "column"))
  )
  # Another mark changes its definition, and nothing else.
  custom <- typst_block_lines(topic_table(d, topic_cols = "subject", topic_continued = "(more to come)"))
  expect_identical(custom[2], "#let topictable-topic-continued = [ (more to come)]")
  expect_identical(custom[-2], default[-2])
  # No mark: a repeated value is the value alone, and the table has no room
  # to ask for (width defs remain for `topictable-topic-cells`).
  none <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", topic_continued = NA)))
  expect_identical(
    none$defs,
    c(.typst_topic_shared_defs("", "subject"), .typst_topic_column_defs("([S1], [S2],)", "()"), .typst_topic_width_defs())
  )
  expect_identical(none$data, parts$data)
  expect_identical(none$builder, parts$builder)
  expect_identical(
    none$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 1L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "column"))
  )
})

test_that("topic_table asks for room for the marks only where every column's width is its content's or a length", {
  d <- data.frame(subject = c("S1", "S1", "S2"), time = c("a", "b", "c"), value = 1:3)
  asking <- c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 2L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = TRUE, rows = 3L, asked = "column"))
  told <- c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 2L), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "column"))
  for (widths in list(NULL, c("auto", "3cm"), c(time = "2.5em", value = ".5in"), c("12pt", "30mm"))) {
    parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", widths = widths)))
    expect_identical(parts$call, asking)
    expect_identical(sum(parts$defs == "#let topictable-topic-width(whole) = {"), 1L)
    expect_identical(sum(parts$defs == "  ([S1],),"), 1L)
  }
  # A share of the table's width has no width to measure for mark room: the
  # call does not ask for mark room and `repeats` is empty (width defs still
  # supply `topictable-topic-cells` for the narrow-column check and plan).
  for (widths in list(c("1fr", "auto"), c("auto", "40%"), c(time = "2cm", value = "2.5fr"))) {
    parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", widths = widths)))
    expect_identical(parts$call, told)
    expect_false(any(grepl("topictable-topic-width", parts$call, fixed = TRUE)))
    expect_identical(
      parts$defs,
      c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("([S1], [S2],)", "()"), .typst_topic_width_defs())
    )
  }
  # With topic_keep_groups = FALSE, the keep-together plan is omitted while width
  # defs and the narrow-column check remain for column-level topic columns.
  tt_no_keep <- topic_table(d, topic_cols = "subject", widths = c("1fr", "auto"), topic_keep_groups = FALSE)
  parts_no_keep <- typst_parts(typst_block_lines(tt_no_keep))
  expect_identical(
    parts_no_keep$call,
    c(.typst_topic_narrow_defs(), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "column", topic_keep = FALSE))
  )
  expect_identical(
    parts_no_keep$defs,
    c(.typst_topic_shared_defs("(continued)", "subject"), .typst_topic_column_defs("([S1], [S2],)", "()"), .typst_topic_width_defs())
  )
  # The heading line the same.
  expect_identical(
    typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", topic_layout = "header", widths = NULL)))$call,
    .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = TRUE, rows = 3L, asked = "header")
  )
  expect_identical(
    typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", topic_layout = "header", widths = c("1fr", "auto"))))$call,
    .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = FALSE, rows = 3L, asked = "header")
  )
})

test_that("topic_table marks a repeated heading line: by default, with another mark, with none", {
  d <- data.frame(Part = c("P1", "P1", "P2"), value = 1:3)
  default <- typst_block_lines(topic_table(d, topic_cols = "Part", topic_layout = "header"))
  parts <- typst_parts(default)
  # No topic column is a column, so the functions are those of the mark and
  # of the heading line, and the values are written as a line shows them.
  expect_identical(
    parts$defs,
    c(.typst_topic_shared_defs("(continued)", "Part"), .typst_topic_line_defs(), .typst_topic_width_defs())
  )
  expect_identical(
    parts$data,
    c(
      "#let topictable-topic-heads = ([*Part*],)",
      "#let topictable-topic-values = (",
      "  (),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([P1], [P2],),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0,), ([1],)),",
      "  (2, (0,), ([2],)),",
      "  (1, (1,), ([3],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(1L, "(auto,) * 1", "right", 0L, "[*value*]"))
  expect_identical(parts$call, .typst_topic_call(1L, 1L, marked_lines = TRUE, asks = TRUE, rows = 3L, asked = "header"))
  custom <- typst_block_lines(topic_table(d, topic_cols = "Part", topic_layout = "header", topic_continued = "(cont.)"))
  expect_identical(custom[2], "#let topictable-topic-continued = [ (cont.)]")
  expect_identical(custom[-2], default[-2])
  # No mark: the heading line is its text alone, which Typst repeats as it
  # is, and there is no function of its mark.
  none <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "Part", topic_layout = "header", topic_continued = NA)))
  expect_identical(none$defs, .typst_topic_shared_defs("", "Part"))
  expect_identical(none$data, parts$data)
  expect_identical(none$call, .typst_topic_call(1L, 1L, marked_lines = FALSE, asks = FALSE, rows = 3L, asked = "header"))
})

test_that("topic_table writes a mixed layout as the form with its outermost topic columns in the heading line", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Treatment = c("10 mg", "10 mg", "20 mg", "10 mg"),
    Subject = c("S1", "S1", "S1", NA),
    Parameter = c("cmax", "tmax", "cmax", "cmax"),
    value = 1:4
  )
  topics <- c("Part", "Treatment", "Subject")
  parts <- typst_parts(typst_block_lines(topic_table(
    d,
    topic_cols = topics,
    topic_layout = c("header", "column", "column"),
    topic_labels = TRUE,
    header_cols = 1,
    widths = c(Parameter = "3cm", value = "auto")
  )))
  # The words and the repeatable values are those of the topic columns that
  # are columns; the column in the heading line has none.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", topics),
      .typst_topic_column_defs(c("()", "([10], [mg], [20],)", "([S1],)"), c("()", "([10 mg],)", "([S1],)")),
      .typst_topic_line_defs(),
      .typst_topic_width_defs()
    )
  )
  # The part is written as a heading line shows it, with its column's name;
  # the others as their cells show them, the missing subject as an empty
  # cell. A row starts a part (1), a treatment (2), a subject (3) or
  # nothing (4): the last one starts a part although its treatment is that
  # of the row above it.
  expect_identical(
    parts$data,
    c(
      "#let topictable-topic-heads = ([*Part*], [*Treatment*], [*Subject*],)",
      "#let topictable-topic-values = (",
      "  (),",
      "  ([10 mg], [20 mg],),",
      "  ([S1], [],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  (),",
      "  (),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0, 0,), ([cmax], [1],)),",
      "  (4, (0, 0, 0,), ([tmax], [2],)),",
      "  (2, (0, 1, 0,), ([cmax], [3],)),",
      "  (1, (1, 0, 1,), ([cmax], [4],)),",
      ")"
    )
  )
  # The widths, the alignment and the row-header rule are those of the data
  # columns: the builder counts them after the topic columns of the form.
  expect_identical(
    parts$builder,
    .typst_topic_builder(3L, "(3cm, auto,)", c("left", "right"), 1L, c("[*Parameter*]", "[*value*]"))
  )
  expect_identical(
    parts$call,
    c(
      .typst_topic_narrow_defs(),
      .typst_topic_keep_defs(3L, 2L),
      .typst_topic_call(1L, 3L, marked_lines = TRUE, asks = TRUE, rows = 4L, asked = c("header", "column", "column"))
    )
  )
  # Named by topic column, in any order, it is the same table.
  expect_identical(
    typst_parts(typst_block_lines(topic_table(
      d,
      topic_cols = topics,
      topic_layout = c(Subject = "column", Part = "header", Treatment = "column"),
      topic_labels = TRUE,
      header_cols = 1,
      widths = c(Parameter = "3cm", value = "auto")
    ))),
    parts
  )
  # Two topic columns in the heading line: their values as the line shows
  # them, and the form 2.
  two <- typst_parts(typst_block_lines(topic_table(
    d,
    topic_cols = topics,
    topic_layout = c("header", "header", "column"),
    topic_labels = TRUE,
    topic_continued = NA,
    header_cols = 1,
    widths = c(Parameter = "3cm", value = "auto")
  )))
  expect_identical(
    two$data[2:11],
    c(
      "#let topictable-topic-values = (",
      "  (),",
      "  (),",
      "  ([S1], [],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  ([Treatment: 10 mg], [Treatment: 20 mg],),",
      "  (),",
      ")"
    )
  )
  expect_identical(
    two$call,
    c(
      .typst_topic_narrow_defs(),
      .typst_topic_keep_defs(3L, 2L),
      .typst_topic_call(2L, 3L, marked_lines = FALSE, asks = FALSE, rows = 4L, asked = c("header", "header", "column"))
    )
  )
})

test_that("a heading line needs a column under it", {
  d <- data.frame(part = "A", subject = "S1")
  expect_error(
    topic_table(d, topic_cols = c("part", "subject"), topic_layout = "header", topic_continued = NA),
    regexp = "`topic_layout = \"header\"` needs at least one column that is not a topic column",
    class = "topictable_error_topic_layout"
  )
  # A topic column shown as a column is one.
  parts <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = c("part", "subject"), topic_layout = c("header", "column"), topic_continued = NA
  )))
  expect_identical(parts$data[10:12], c("#let topictable-topic-rows = (", "  (1, (0, 0,), ()),", ")"))
  expect_identical(
    parts$call,
    c(
      .typst_topic_narrow_defs(),
      .typst_topic_keep_defs(2L, 0L),
      .typst_topic_call(1L, 2L, marked_lines = FALSE, asks = FALSE, rows = 1L, asked = c("header", "column"))
    )
  )
})

test_that("topic_table writes the values of a heading line with their column's name, or as (blank) and (missing)", {
  d <- data.frame(Part = c("A", "A", "A", "B"), Subject = c("", NA, "S_1", "S_1"), value = 1:4)
  parts <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = c("Part", "Subject"), topic_layout = "header", topic_continued = NA
  )))
  # A missing and an empty value are two values, and read differently. A
  # row is a group's first also where only the outer value changes.
  expect_identical(
    parts$data[6:15],
    c(
      "#let topictable-topic-pieces = (",
      "  ([A], [B],),",
      "  ([(blank)], [(missing)], [S\\_1],),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0,), ([1],)),",
      "  (2, (0, 1,), ([2],)),",
      "  (2, (0, 2,), ([3],)),",
      "  (1, (1, 2,), ([4],)),",
      ")"
    )
  )
  labelled <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = c("Part", "Subject"), topic_layout = "header", topic_labels = TRUE, topic_continued = NA
  )))
  expect_identical(
    labelled$data[7:8],
    c("  ([Part: A], [Part: B],),", "  ([Subject: (blank)], [Subject: (missing)], [Subject: S\\_1],),")
  )
  expect_identical(labelled$data[-(7:8)], parts$data[-(7:8)])
})

test_that("topic_table escapes Typst-significant characters in cell and topic text, and in column names", {
  d <- data.frame(`Sub_ject` = c("S1*", "S1*"), `AUC*` = c("a_b", "c"), `Cmax#1` = 1:2, check.names = FALSE)
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "Sub_ject")))
  expect_identical(parts$data[c(1, 3, 9)], c("#let topictable-topic-heads = ([*Sub\\_ject*],)", "  ([S1\\*],),", "  (1, (0,), ([a\\_b], [1],)),"))
  expect_identical(parts$builder, .typst_topic_builder(1L, "(auto,) * 2", c("left", "right"), 0L, c("[*AUC\\**]", "[*Cmax\\#1*]")))
  # In a heading line, with its column's name.
  expect_identical(
    typst_parts(typst_block_lines(topic_table(
      d, topic_cols = "Sub_ject", topic_layout = "header", topic_labels = TRUE, topic_continued = NA
    )))$data[6],
    "  ([Sub\\_ject: S1\\*],),"
  )
  # The name and the caption in the error messages, and in what the table
  # says of itself, are Typst strings, escaped as such.
  d_quote <- data.frame(`Sub"ject\\` = "S1", value = 1, check.names = FALSE)
  out <- typst_block_lines(topic_table(d_quote, topic_cols = "Sub\"ject\\", caption = "A \"quoted\" \\ caption"))
  expect_identical(
    out[c(12, 29)],
    c(
      "#let topictable-topic-names = (\"Sub\\\"ject\\\\\",)",
      "#let topictable-topic-where = \"in the table \\\"A \\\"quoted\\\" \\\\ caption\\\", \""
    )
  )
  expect_true(
    .typst_topic_record("0", "column", "A \"quoted\" \\ caption") %in% typst_parts(out)$call
  )
})

test_that("topic_table writes the minus of a numeric column, a topic column among them", {
  d <- data.frame(dose = c(-1.5, -1.5), label = c("-1.5", "a-b"), change = c(-2L, 3L))
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "dose", topic_continued = NA)))
  expect_identical(
    parts$data[c(3, 9:10)],
    c(
      "  ([\\u{2212}1.5],),",
      "  (1, (0,), ([\\-1.5], [\\u{2212}2],)),",
      "  (2, (0,), ([a\\-b], [3],)),"
    )
  )
  # The word the column must be wide enough for is the number as shown.
  expect_identical(sum(parts$defs == "  ([\\u{2212}1.5],),"), 1L)
  expect_identical(
    typst_parts(typst_block_lines(topic_table(d, topic_cols = "dose", topic_layout = "header", topic_continued = NA)))$data[6],
    "  ([\\u{2212}1.5],),"
  )
})

test_that("topic_table writes raw_cols columns as given, in a table with topic columns too", {
  d <- data.frame(subject = c("S1", "S1"), Parameter = c("r_sq", "k"), Name = c("$r^2$", "$k$"))
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "subject", raw_cols = "Name")))
  expect_identical(parts$data[9:10], c("  (1, (0,), ([r\\_sq], [$r^2$],)),", "  (2, (0,), ([k], [$k$],)),"))
})

test_that("topic_table uses caption to name the table in a refusal and in what it says of itself", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  out <- typst_block_lines(topic_table(d, topic_cols = "subject", caption = "Listing of things"))
  expect_identical(out[29], "#let topictable-topic-where = \"in the table \\\"Listing of things\\\", \"")
  expect_identical(sum(typst_parts(out)$call == .typst_topic_record("0", "column", "Listing of things")), 1L)
  # The caption is not written with the table: Quarto's wrapper has it.
  expect_identical(sum(grepl("Listing of things", out, fixed = TRUE)), 2L)
  # Without a caption the messages name no table.
  plain <- typst_block_lines(topic_table(d, topic_cols = "subject"))
  expect_identical(plain[29], "#let topictable-topic-where = \"\"")
  expect_identical(sum(typst_parts(plain)$call == .typst_topic_record("0", "column")), 1L)
})

test_that("the Typst functions that find the form of an \"auto\" table are exactly these", {
  # Three topic columns, of which two can be in the heading line.
  expect_identical(
    .typst_topic_auto_defs(3L, 2L),
    c(
      "#let topictable-topic-tallest(width, bodies) = calc.max(0pt, ..bodies.map(body => measure(width: width, body).height))",
      "#let topictable-topic-form-fits(form, avail) = {",
      "  let whole = topictable-topic-table(",
      "    form, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain, topictable-topic-plain,",
      "  )",
      "  let cells = topictable-topic-cells(whole)",
      "  if cells == none { return false }",
      "  let count = cells.columns.len()",
      "  let word-widths = topictable-topic-words.map(words => topictable-topic-word-width(words))",
      "  let probe = table(",
      "    columns: whole.columns,",
      "    ..cells.head,",
      "    ..if cells.lines.len() > 0 {",
      "      (table.cell(colspan: count, stack(",
      "        block(height: 0pt, stack(..cells.lines)),",
      "        layout(size => block(height: topictable-topic-tallest(size.width, cells.lines))),",
      "      )),)",
      "    },",
      "    ..range(count).map(column => stack(",
      "      block(height: 0pt, stack(..cells.columns.at(column))),",
      "      ..if column < 3 - form {",
      "        (layout(size => {",
      "          let needed = word-widths.at(form + column)",
      "          if needed > size.width + 0.01pt { block(height: 1000000000pt) } else {",
      "            block(height: topictable-topic-tallest(size.width, topictable-topic-values.at(form + column).map(value => {",
      "              set text(hyphenate: false)",
      "              value",
      "            })))",
      "          }",
      "        }),)",
      "      },",
      "    )),",
      "  )",
      "  let tall = measure(width: avail, probe).height",
      "  let (width, height) = if page.flipped { (page.height, page.width) } else { (page.width, page.height) }",
      "  if height == auto { return tall < 100000000pt }",
      "  let margins = topictable-topic-margin(\"top\", width, height) + topictable-topic-margin(\"bottom\", width, height)",
      "  tall <= height - margins + 0.01pt",
      "}",
      "#let topictable-topic-fitting(avail) = {",
      "  let form = 0",
      "  while form < 2 and not topictable-topic-form-fits(form, avail) { form += 1 }",
      "  form",
      "}"
    )
  )
})

test_that("the call of an \"auto\" table finds its form first, and then tells, measures and writes it in that form", {
  expect_identical(
    .typst_topic_auto_call(marked_lines = TRUE, asks = TRUE, rows = 12L, caption = "Listing 1"),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let form = topictable-topic-fitting(size.width)",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 12)",
      "  let claim = topictable-topic-width(topictable-topic-table(",
      "    form,",
      "    topictable-topic-plain,",
      "    topictable-topic-plain,",
      "    topictable-topic-claim,",
      "    topictable-topic-line-claim,",
      "  )) <= size.width",
      "  let cols = topictable-topic-narrow(form, size.width, topictable-topic-head.with(claim: claim), if claim { topictable-topic-line-claim } else { topictable-topic-plain })",
      "  let plan = topictable-topic-plan(form, size.width, cols, if claim { topictable-topic-line-claim } else { topictable-topic-plain })",
      "  [#metadata((caption: \"Listing 1\", asked: (\"auto\",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    form,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head.with(claim: claim),",
      "    topictable-topic-line.with(id, claim: claim),",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "    plan: plan,",
      "  )",
      "  topictable-topic-line-shown.update(shown => shown.filter(entry => entry.first() != id))",
      "}))"
    )
  )
  # No mark, and so no room to ask for and no function for the heading
  # line's mark.
  expect_identical(
    .typst_topic_auto_call(marked_lines = FALSE, asks = FALSE, rows = 7L),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let form = topictable-topic-fitting(size.width)",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 7)",
      "  let cols = topictable-topic-narrow(form, size.width, topictable-topic-head, topictable-topic-plain)",
      "  let plan = topictable-topic-plan(form, size.width, cols, topictable-topic-plain)",
      "  [#metadata((caption: none, asked: (\"auto\",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    form,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head,",
      "    topictable-topic-plain,",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "    plan: plan,",
      "  )",
      "}))"
    )
  )
  # With topic_keep = FALSE, the narrow-column check stays and no plan is computed or passed.
  expect_identical(
    .typst_topic_auto_call(marked_lines = FALSE, asks = FALSE, rows = 7L, topic_keep = FALSE),
    c(
      "#topictable-topic-guard(layout(size => context {",
      "  let form = topictable-topic-fitting(size.width)",
      "  let id = here()",
      "  let starts = topictable-topic-starts(id, 7)",
      "  let cols = topictable-topic-narrow(form, size.width, topictable-topic-head, topictable-topic-plain)",
      "  [#metadata((caption: none, asked: (\"auto\",), heading: topictable-topic-names.slice(0, form), columns: topictable-topic-names.slice(form)))<topictable-topic-form>]",
      "  topictable-topic-table(",
      "    form,",
      "    topictable-topic-first,",
      "    topictable-topic-more,",
      "    topictable-topic-head,",
      "    topictable-topic-plain,",
      "    starts: starts,",
      "    mark: topictable-topic-mark.with(id),",
      "  )",
      "}))"
    )
  )
})

test_that("\"auto\" is a layout for all the topic columns of a table", {
  topics <- c("Part", "Treatment", "Subject")
  expect_identical(.resolve_topic_layout_for_cols("auto", topics), c("auto", "auto", "auto"))
  expect_identical(.resolve_topic_layout_for_cols("auto", "Subject"), "auto")
  # Said for each of them, it is the same.
  expect_identical(.resolve_topic_layout_for_cols(c("auto", "auto", "auto"), topics), c("auto", "auto", "auto"))
  expect_identical(
    .resolve_topic_layout_for_cols(c(Subject = "auto", Part = "auto", Treatment = "auto"), topics),
    c("auto", "auto", "auto")
  )
  # With another layout for some of the topic columns it is refused.
  d3 <- data.frame(Part = "A", Treatment = "T1", Subject = "S1", value = 1)
  for (mixed in list(c("auto", "column", "column"), c("header", "auto", "auto"), c(Part = "header", Treatment = "column", Subject = "auto"))) {
    expect_error(
      topic_table(d3, topic_cols = topics, topic_layout = mixed),
      "`topic_layout` cannot mix \"auto\" with \"column\" or \"header\".",
      fixed = TRUE,
      class = "topictable_error_topic_layout"
    )
  }
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  expect_error(
    topic_table(d, topic_cols = c("Part", "Subject"), topic_layout = c("auto", "header")),
    "`topic_layout` cannot mix \"auto\" with \"column\" or \"header\".",
    fixed = TRUE,
    class = "topictable_error_topic_layout"
  )
})

test_that("topic_table writes an \"auto\" table with what every form of it needs", {
  d <- data.frame(
    Part = c("P1", "P1", "P1", "P2"),
    Subject = c("S1", "S1", NA, "S1"),
    Parameter = c("cmax", "tmax", "cmax", "cmax"),
    value = 1:4
  )
  topics <- c("Part", "Subject")
  parts <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = topics, caption = "Listing 1", topic_layout = "auto", topic_labels = TRUE
  )))
  # Either topic column can be a column or in the heading line: the words
  # and the repeatable values of both, the functions of the columns, of the
  # heading line's mark and of the width, which finding the form reads the
  # table's cells with.
  expect_identical(
    parts$defs,
    c(
      .typst_topic_shared_defs("(continued)", topics),
      .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("([P1],)", "([S1],)"), caption = "Listing 1"),
      .typst_topic_line_defs(),
      .typst_topic_width_defs()
    )
  )
  # The values as a cell shows them and as a heading line does, for both.
  expect_identical(
    parts$data,
    c(
      "#let topictable-topic-heads = ([*Part*], [*Subject*],)",
      "#let topictable-topic-values = (",
      "  ([P1], [P2],),",
      "  ([S1], [],),",
      ")",
      "#let topictable-topic-pieces = (",
      "  ([Part: P1], [Part: P2],),",
      "  ([Subject: S1], [Subject: (missing)],),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0, 0,), ([cmax], [1],)),",
      "  (3, (0, 0,), ([tmax], [2],)),",
      "  (2, (0, 1,), ([cmax], [3],)),",
      "  (1, (1, 0,), ([cmax], [4],)),",
      ")"
    )
  )
  expect_identical(parts$builder, .typst_topic_builder(2L, "(auto,) * 2", c("left", "right"), 0L, c("[*Parameter*]", "[*value*]")))
  # The narrow-column check, keep-together plan, and auto-form functions come
  # after the builder, followed by the call.
  expect_identical(
    parts$call,
    c(
      .typst_topic_narrow_defs(),
      .typst_topic_keep_defs(2L, 2L),
      .typst_topic_auto_defs(2L, 2L),
      .typst_topic_auto_call(marked_lines = TRUE, asks = TRUE, rows = 4L, caption = "Listing 1")
    )
  )
  # Without a mark, and with a width that is a share of the table's: no
  # function of the mark's, no room to ask for; the width functions stay,
  # for the cells.
  plain <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = topics, topic_layout = "auto", topic_labels = TRUE,
    topic_continued = NA, widths = c("1fr", "auto")
  )))
  expect_identical(
    plain$defs,
    c(
      .typst_topic_shared_defs("", topics),
      .typst_topic_column_defs(c("([P1], [P2],)", "([S1],)"), c("()", "()")),
      .typst_topic_width_defs()
    )
  )
  expect_identical(
    plain$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(2L, 2L), .typst_topic_auto_defs(2L, 2L), .typst_topic_auto_call(marked_lines = FALSE, asks = FALSE, rows = 4L))
  )
  shared <- typst_parts(typst_block_lines(topic_table(
    d, topic_cols = topics, topic_layout = "auto", topic_labels = TRUE, widths = c("1fr", "auto")
  )))
  expect_identical(
    shared$call,
    c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(2L, 2L), .typst_topic_auto_defs(2L, 2L), .typst_topic_auto_call(marked_lines = TRUE, asks = FALSE, rows = 4L))
  )
})

test_that("an \"auto\" table keeps a column: with only topic columns the innermost one is never in the heading line", {
  d <- data.frame(Part = c("A", "A"), Subject = c("S1", "S2"))
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = c("Part", "Subject"), topic_layout = "auto")))
  # The last form has one topic column in the heading line, of two.
  pre2 <- c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(2L, 0L))
  expect_identical(parts$call[seq_along(pre2)], pre2)
  expect_identical(parts$call[length(pre2) + seq_along(.typst_topic_auto_defs(2L, 1L))], .typst_topic_auto_defs(2L, 1L))
  expect_identical(parts$data[6:9], c("#let topictable-topic-pieces = (", "  ([A],),", "  (),", ")"))
  # One topic column and nothing else: it stays a column, and the table is
  # written as one that finds its form among the one it has.
  one <- data.frame(Subject = c("S1", "S1"))
  parts_one <- typst_parts(typst_block_lines(topic_table(one, topic_cols = "Subject", topic_layout = "auto")))
  pre1 <- c(.typst_topic_narrow_defs(), .typst_topic_keep_defs(1L, 0L))
  expect_identical(parts_one$call[seq_along(pre1)], pre1)
  expect_identical(parts_one$call[length(pre1) + seq_along(.typst_topic_auto_defs(1L, 0L))], .typst_topic_auto_defs(1L, 0L))
  # Without rows the table is a plain one, with its topic columns as
  # columns.
  expect_identical(
    typst_block_lines(topic_table(d[0, ], topic_cols = c("Part", "Subject"), topic_layout = "auto"))[6],
    "  table.header(repeat: true, table.hline(), [*Part*], [*Subject*], table.hline(),),"
  )
})

test_that(".typst_column_text writes a number's minus as U+2212 and leaves every other hyphen-minus escaped", {
  # The sign of a number and of its exponent, in an integer and in a double
  # column; a missing value is an empty cell.
  expect_identical(.typst_column_text(c(-3L, 4L, NA)), c("\\u{2212}3", "4", ""))
  expect_identical(
    .typst_column_text(c(-1.5, 1e-10, -1e-10, 2e+10, -Inf, NA)),
    c("\\u{2212}1.5", "1e\\u{2212}10", "\\u{2212}1e\\u{2212}10", "2e\\+10", "\\u{2212}Inf", "")
  )
  # A text, a factor, a date and a date-time are not numbers: their `-` is
  # escaped, which Typst shows as a hyphen-minus.
  expect_identical(.typst_column_text(c("-1.5", "x -2", "1e-10", NA)), c("\\-1.5", "x \\-2", "1e\\-10", ""))
  expect_identical(.typst_column_text(factor(c("-1", "a-b"))), c("\\-1", "a\\-b"))
  expect_identical(.typst_column_text(as.Date(c("2024-01-05", NA))), c("2024\\-01\\-05", ""))
  expect_identical(
    .typst_column_text(as.POSIXct("2024-01-05 10:00:00", tz = "UTC")),
    "2024\\-01\\-05 10:00:00"
  )
  # A raw column is written as given, a number in it too.
  expect_identical(.typst_column_text(c(-1.5, 2), raw = TRUE), c("-1.5", "2"))
  expect_identical(.typst_column_text("$-x$", raw = TRUE), "$-x$")
  # No cell.
  expect_identical(.typst_column_text(numeric(0)), character(0))
  expect_identical(.typst_column_text(character(0)), character(0))
})

test_that(".typst_string quotes a string for Typst code", {
  expect_identical(.typst_string(c("Part", "a \"b\" \\ c")), c("\"Part\"", "\"a \\\"b\\\" \\\\ c\""))
  expect_identical(.typst_string("a\nb\rc\td"), "\"a\\nb\\rc\\td\"")
  expect_identical(.typst_string(character(0)), character(0))
})

test_that("a caption with a newline and backticks cannot close the Typst fence", {
  d <- data.frame(g = c("A", "B"), v = 1:2)
  out <- typst_block_lines(topic_table(d, "g", caption = "x\n```"))
  expect_identical(which(startsWith(out, "```")), c(1L, length(out)))
  expect_true(any(grepl("in the table \\\"x\\n```\\\"", out, fixed = TRUE)))
})

test_that("the continuation mark is \"(continued)\" by default, another text, or none", {
  d <- data.frame(subject = c("S1", "S1"), value = 1:2)
  expect_identical(topic_table(d, "subject")$options$topic$continued, "(continued)")
  expect_identical(format(topic_table(d, "subject"))[[1L]], "#let topictable-topic-continued = [ (continued)]")
  expect_identical(topic_table(d, "subject", topic_continued = "(cont.)")$options$topic$continued, "(cont.)")
  expect_identical(format(topic_table(d, "subject", topic_continued = "(cont.)"))[[1L]], "#let topictable-topic-continued = [ (cont.)]")
  expect_identical(topic_table(d, "subject", topic_continued = NULL)$options$topic$continued, "(continued)")
  for (none in list(NA, NA_character_, NA_real_, NA_integer_)) {
    tbl <- topic_table(d, "subject", topic_continued = none)
    expect_null(tbl$options$topic$continued)
    expect_identical(format(tbl)[[1L]], "#let topictable-topic-continued = []")
  }
  # The mark follows a value after one space: spaces around it are dropped.
  expect_identical(topic_table(d, "subject", topic_continued = "  more ")$options$topic$continued, "more")
  expect_identical(format(topic_table(d, "subject", topic_continued = "  more "))[[1L]], "#let topictable-topic-continued = [ more]")
  # The mark is text, escaped like a cell when emitted.
  expect_identical(format(topic_table(d, "subject", topic_continued = "*cont_d*"))[[1L]], "#let topictable-topic-continued = [ \\*cont\\_d\\*]")
  for (blank in list("", " ", "  ", "\u00a0", "\u200b")) {
    expect_error(
      topic_table(d, topic_cols = "subject", topic_continued = blank),
      "`topic_continued` must be NA or a single non-blank string.",
      fixed = TRUE,
      class = "topictable_error_topic_continued"
    )
  }
  for (bad in list(1, c("a", "b"), character(0), TRUE, c(NA, NA), list(NA))) {
    expect_error(
      topic_table(d, topic_cols = "subject", topic_continued = bad),
      "`topic_continued` must be NA or a single non-blank string.",
      fixed = TRUE,
      class = "topictable_error_topic_continued"
    )
  }
})

test_that(".resolve_topic_layout_for_cols gives each topic column \"column\" or \"header\"", {
  topics <- c("Part", "Treatment", "Subject")
  # One value is for every topic column.
  expect_identical(.resolve_topic_layout_for_cols("column", topics), c("column", "column", "column"))
  expect_identical(.resolve_topic_layout_for_cols("header", topics), c("header", "header", "header"))
  # One value for each, in the topic columns' order or named by them.
  expect_identical(.resolve_topic_layout_for_cols(c("header", "column", "column"), topics), c("header", "column", "column"))
  expect_identical(
    .resolve_topic_layout_for_cols(c(Subject = "column", Part = "header", Treatment = "header"), topics),
    c("header", "header", "column")
  )
  expect_identical(.resolve_topic_layout_for_cols(c(Subject = "header"), "Subject"), "header")
  # A table without topic columns has none to place.
  expect_identical(.resolve_topic_layout_for_cols("column"), character(0))
  expect_identical(.resolve_topic_layout_for_cols("header"), character(0))
})

test_that("topic_layout validation refuses values that are not a layout, or not one for each topic column", {
  topics <- c("Part", "Subject")
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  expect_identical(topic_table(d, topic_cols = topics, topic_layout = NULL), topic_table(d, topic_cols = topics))
  for (bad in list("row", 1, NA_character_, c("column", NA), character(0), TRUE, c("header", "row"))) {
    expect_error(
      topic_table(d, topic_cols = topics, topic_layout = bad),
      "`topic_layout` must be \"column\", \"header\", or \"auto\" (a single value or one per topic column).",
      fixed = TRUE,
      class = "topictable_error_topic_layout"
    )
  }
  expect_error(
    topic_table(d, topic_cols = topics, topic_layout = c("header", "column", "column")),
    regexp = "must be a single value, or one value for each of the 2 topic column\\(s\\), named or in their order",
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d, topic_cols = character(0), topic_layout = c("header", "column")),
    regexp = "one value for each of the 0 topic column\\(s\\)",
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d, topic_cols = topics, topic_layout = c(Part = "header", "column")),
    "`topic_layout` must name every element or none of them.",
    fixed = TRUE,
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d, topic_cols = topics, topic_layout = c(Part = "header", Part = "column")),
    "`topic_layout` names column(s) more than once: \"Part\".",
    fixed = TRUE,
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d, topic_cols = topics, topic_layout = c(Part = "header", value = "column")),
    regexp = "`topic_layout` names column\\(s\\) that are not topic columns: 'value'",
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d, topic_cols = topics, topic_layout = c(Part = "header")),
    regexp = "`topic_layout` is missing an entry for topic column\\(s\\): 'Subject'",
    class = "topictable_error_topic_layout"
  )
})

test_that("only the outermost topic columns can be in the heading line", {
  topics <- c("Part", "Treatment", "Subject")
  d3 <- data.frame(Part = "A", Treatment = "T1", Subject = "S1", value = 1)
  expect_error(
    topic_table(d3, topic_cols = topics, topic_layout = c("column", "header", "column")),
    "`topic_layout` must place all \"header\" values before \"column\" values.",
    fixed = TRUE,
    class = "topictable_error_topic_layout"
  )
  expect_error(
    topic_table(d3, topic_cols = topics, topic_layout = c(Subject = "header", Part = "header", Treatment = "column")),
    regexp = "puts the topic column 'Subject' in the heading line and 'Treatment', which is outside it, in a column",
    class = "topictable_error_topic_layout"
  )
  d <- data.frame(Part = "A", Subject = "S1", value = 1)
  expect_error(
    topic_table(d, topic_cols = c("Part", "Subject"), topic_layout = c("column", "header")),
    "`topic_layout` must place all \"header\" values before \"column\" values.",
    fixed = TRUE,
    class = "topictable_error_topic_layout"
  )
})

test_that("topic_table emits an ordinary repeating-header table without topic_cols", {
  d <- data.frame(x = 1:2, y = c("a", "b"))
  out <- typst_block_lines(topic_table(d))
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 2,",
      "  align: (right, left,),",
      "  stroke: none,",
      "  table.header(repeat: true, table.hline(), [*x*], [*y*], table.hline(),),",
      "  [1], [a],",
      "  [2], [b],",
      "  table.hline(),",
      ")",
      "```"
    )
  )
  expect_no_match(paste(out, collapse = "\n"), "table.header(level:", fixed = TRUE)
})

test_that("topic_table right-aligns numeric columns and left-aligns others by default", {
  d <- data.frame(n = 1, s = "a")
  out <- typst_block_lines(topic_table(d))
  expect_match(out[4], "align: \\(right, left,\\)")
})

test_that("topic_table honors an explicit named align argument", {
  d <- data.frame(n = 1, s = "a")
  out <- typst_block_lines(topic_table(d, align = c(n = "center", s = "right")))
  expect_match(out[4], "align: \\(center, right,\\)")
})

test_that("topic_table errors on an invalid align value", {
  d <- data.frame(n = 1)
  expect_error(
    topic_table(d, align = c(n = "sideways")),
    regexp = "must be",
    class = "topictable_error_align"
  )
})

test_that("resolve_typst_align accepts a partial named align and fills omitted columns with defaults", {
  d <- data.frame(a = "x", n = 1, b = "y")
  expect_identical(resolve_typst_align(d, c(b = "center")), c("left", "right", "center"))
  expect_identical(resolve_typst_align(d, NULL), c("left", "right", "left"))
  tbl <- topic_table(d, align = c(b = "center"))
  expect_identical(tbl$align, c("left", "right", "center"))
  expect_identical(format(tbl)[3], "  align: (left, right, center,),")
  # With a topic column: omitted data columns still take their defaults.
  d_topic <- data.frame(g = "G1", a = "x", n = 1, b = "y")
  tbl_topic <- topic_table(d_topic, topic_cols = "g", align = c(b = "center"))
  expect_identical(tbl_topic$align, c("left", "right", "center"))
  expect_true("    align: (left,) * (1 - form) + (left, right, center,)," %in% format(tbl_topic))
})

test_that("resolve_typst_align refuses unknown, duplicated, blank, and NA names", {
  d <- data.frame(a = "x", n = 1, b = "y")
  err_unknown <- expect_error(
    resolve_typst_align(d, c(z = "left")),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_unknown),
    "`align` names column(s) that are not data columns: 'z'"
  )
  # A topic column is not a data column.
  d_topic <- data.frame(g = "G1", a = "x", n = 1)
  err_topic <- expect_error(
    topic_table(d_topic, topic_cols = "g", align = c(g = "center")),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_topic),
    "`align` names column(s) that are not data columns: 'g'"
  )
  err_dup <- expect_error(
    resolve_typst_align(d, c(a = "left", a = "right")),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_dup),
    "`align` names column(s) more than once: 'a'"
  )
  err_blank <- expect_error(
    resolve_typst_align(d, c(a = "left", "center")),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_blank),
    "`align` must name every value or none of them."
  )
  err_only_blank <- expect_error(
    resolve_typst_align(d, stats::setNames("left", "")),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_only_blank),
    "`align` must name every value or none of them."
  )
  err_na <- expect_error(
    resolve_typst_align(d, stats::setNames(c("left", "center"), c("a", NA_character_))),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err_na),
    "`align` must name every value or none of them."
  )
})

test_that("resolve_typst_align errors when an unnamed align has the wrong length", {
  d <- data.frame(n = 1, s = "a")
  err <- expect_error(
    resolve_typst_align(d, "left"),
    class = "topictable_error_align"
  )
  expect_identical(
    conditionMessage(err),
    "`align` must be named, or the same length as the number of (non-topic) columns."
  )
})

test_that("topic_table handles NA cells as empty", {
  d <- data.frame(x = c(1, NA))
  out <- paste(typst_block_lines(topic_table(d)), collapse = "\n")
  expect_match(out, "[]", fixed = TRUE)
})

test_that("resolve_typst_caption gives a single string, NULL for NULL/NA, and refuses empty or blank strings", {
  expect_null(resolve_typst_caption(NULL))
  expect_null(resolve_typst_caption(NA))
  expect_null(resolve_typst_caption(NA_character_))
  expect_identical(resolve_typst_caption("A caption"), "A caption")
  expect_identical(resolve_typst_caption(factor("A caption")), "A caption")
  for (blank in list("", "  ", " \u00a0")) {
    expect_error(
      resolve_typst_caption(blank),
      "`caption` must have visible text; use NULL or NA for no caption.",
      fixed = TRUE,
      class = "topictable_error_caption"
    )
  }
  expect_error(resolve_typst_caption(c("a", "b")), regexp = "`caption` must be a single string", class = "topictable_error_caption")
  expect_error(resolve_typst_caption(character(0)), regexp = "`caption` must be a single string", class = "topictable_error_caption")
  expect_error(resolve_typst_caption(1), regexp = "`caption` must be a single string", class = "topictable_error_caption")
})

test_that("topic_table frames the data with rules above and below the header and at the end, even with no rows", {
  out <- typst_block_lines(topic_table(data.frame(x = numeric(0))))
  expect_identical(
    out,
    c(
      "```{=typst}",
      "#table(",
      "  columns: 1,",
      "  align: (right,),",
      "  stroke: none,",
      "  table.header(repeat: true, table.hline(), [*x*], table.hline(),),",
      "  table.hline(),",
      ")",
      "```"
    )
  )
})

test_that("topic_table separates the row-header columns with a vertical rule", {
  d <- data.frame(Option = c("a", "b"), Value = 1:2, Default = 1:2)
  out <- typst_block_lines(topic_table(d, header_cols = 1))
  expect_identical(
    out[3:7],
    c(
      "  columns: 3,",
      "  align: (left, right, right,),",
      "  stroke: none,",
      "  table.vline(x: 1),",
      "  table.header(repeat: true, table.hline(), [*Option*], [*Value*], [*Default*], table.hline(),),"
    )
  )
  # None, the default, writes no vertical rule.
  expect_no_match(paste(typst_block_lines(topic_table(d, header_cols = 0)), collapse = "\n"), "vline", fixed = TRUE)
})

test_that("topic_table refuses a header_cols that is not a count of leading data columns", {
  d <- data.frame(a = 1, b = 2)
  for (bad in list(2, -1, 1.5, NA_real_, c(1, 1), "1")) {
    expect_error(
      topic_table(d, header_cols = bad),
      regexp = "`header_cols` must be a single whole number from 0 to 1",
      class = "topictable_error_header_cols"
    )
  }
})

test_that("topic_table sets column widths from widths, named or in order", {
  d <- data.frame(Option = "a", Description = "b")
  expect_identical(typst_block_lines(topic_table(d, widths = c(Description = "1fr", Option = "auto")))[3], "  columns: (auto, 1fr,),")
  expect_identical(typst_block_lines(topic_table(d, widths = c("3cm", "40%")))[3], "  columns: (3cm, 40%,),")
  # Widths are for the data columns. A topic column shown as a column takes
  # its automatic width, and one in the heading line takes none: the
  # table's builder puts an automatic track before the data columns' for
  # each topic column that the form has as a column.
  d_topic <- data.frame(subject = "S1", Option = "a", Description = "b")
  for (layout in c("column", "header")) {
    builder <- typst_parts(typst_block_lines(
      topic_table(d_topic, topic_cols = "subject", topic_layout = layout, widths = c("3cm", "2.5fr"))
    ))$builder
    expect_identical(sum(builder == "    columns: (auto,) * (1 - form) + (3cm, 2.5fr,),"), 1L)
  }
  # A table with no rows, which is a plain one, has them written out.
  expect_identical(
    typst_block_lines(topic_table(d_topic[0, ], topic_cols = "subject", topic_layout = "column", widths = c("3cm", "2.5fr")))[3],
    "  columns: (auto, 3cm, 2.5fr,),"
  )
  expect_identical(
    typst_block_lines(topic_table(d_topic[0, ], topic_cols = "subject", topic_layout = "header", widths = c("3cm", "2.5fr")))[3],
    "  columns: (3cm, 2.5fr,),"
  )
})

test_that("resolve_typst_widths gives leading columns their automatic width", {
  d <- data.frame(a = 1, b = 2)
  expect_identical(resolve_typst_widths(d, NULL, n_lead = 2L), "4")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 2L), "(auto, auto, 1fr, 2cm,)")
  expect_identical(resolve_typst_widths(d, c("1fr", "2cm"), n_lead = 0L), "(1fr, 2cm,)")
})

test_that("resolve_typst_widths refuses widths that are missing, the wrong length, or not Typst track sizes", {
  d <- data.frame(a = 1, b = 2)
  expect_error(resolve_typst_widths(d, c(a = "auto")), regexp = "missing an entry for column\\(s\\): 'b'", class = "topictable_error_widths")
  expect_error(resolve_typst_widths(d, "auto"), regexp = "must be named, or the same length", class = "topictable_error_widths")
  expect_error(resolve_typst_widths(d, c("auto", "wide")), regexp = "must be Typst track sizes.*'wide'", class = "topictable_error_widths")
  expect_error(resolve_typst_widths(d, c("auto", NA)), regexp = "must be Typst track sizes.*NA", class = "topictable_error_widths")
  expect_error(resolve_typst_widths(d, c(1, 2)), regexp = "must be a character vector", class = "topictable_error_widths")
  expect_identical(resolve_typst_widths(d, NULL), "2")
})

test_that("resolve_typst_widths takes every name or none, each a data column once", {
  d <- data.frame(a = 1, b = 2)
  # A partly named vector is refused, not read by its names alone.
  expect_error(resolve_typst_widths(d, c(a = "1fr", "2fr")), regexp = "`widths` must name every width or none", class = "topictable_error_widths")
  # A name that is not a column is named in the error, even beside a
  # missing column.
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", z = "2fr")),
    regexp = "`widths` names column\\(s\\) that are not data columns: 'z'",
    class = "topictable_error_widths"
  )
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", b = "2fr", c = "auto")),
    regexp = "not data columns: 'c'",
    class = "topictable_error_widths"
  )
  expect_error(
    resolve_typst_widths(d, c(a = "1fr", a = "2fr", b = "auto")),
    regexp = "`widths` names column\\(s\\) more than once: 'a'",
    class = "topictable_error_widths"
  )
})

test_that("resolve_typst_widths accepts lengths and fractions with or without a leading zero", {
  d <- data.frame(a = 1, b = 2, c = 3, d = 4)
  expect_identical(resolve_typst_widths(d, c(".5cm", "0.5fr", "12.25pt", "auto")), "(.5cm, 0.5fr, 12.25pt, auto,)")
  expect_error(resolve_typst_widths(d, c("5.cm", "1fr", "1fr", "1fr")), regexp = "'5.cm'", class = "topictable_error_widths")
})

test_that("topic_table refuses a topic_labels that is not a single TRUE or FALSE", {
  d <- data.frame(subject = "S1", value = 1)
  for (bad in list("yes", 1, NA, c(TRUE, TRUE), logical(0))) {
    expect_error(
      topic_table(d, topic_cols = "subject", topic_labels = bad),
      regexp = "`topic_labels` must be a single TRUE or FALSE",
      class = "topictable_error_topic_labels"
    )
  }
  expect_identical(
    typst_parts(typst_block_lines(
      topic_table(d, topic_cols = "subject", topic_labels = FALSE, topic_layout = "header", topic_continued = NA)
    ))$data[6],
    "  ([S1],),"
  )
})

test_that("topic_rule and topic_rule_show resolve defaults and refuse non-boolean values", {
  d <- data.frame(subject = "S1", value = 1)
  expect_identical(topic_table(d, topic_cols = "subject")$options$topic$rule$show, FALSE)
  expect_identical(topic_table(d, topic_cols = "subject", topic_rule = TRUE)$options$topic$rule$show, TRUE)
  expect_identical(topic_table(d, topic_cols = "subject", topic_rule = FALSE)$options$topic$rule$show, FALSE)
  for (bad in list("yes", c(TRUE, TRUE), 1, logical(0))) {
    expect_error(
      topic_table(d, topic_cols = "subject", topic_rule = bad),
      class = "topictable_error_topic_rule"
    )
    expect_error(
      topic_table(d, topic_cols = "subject", topic_rule_show = bad),
      class = "topictable_error_topic_rule_show"
    )
  }
  expect_error(
    topic_table(d, topic_cols = "subject", topic_rules = TRUE),
    class = "topictable_error_options"
  )
})

test_that("topic_keep_groups defaults to TRUE and refuses non-boolean values", {
  d <- data.frame(subject = c("S1", "S1", "S2"), value = 1:3)
  tt <- topic_table(d, topic_cols = "subject")
  expect_identical(tt$options$topic$keep_groups, TRUE)
  expect_identical(topic_table(d, topic_cols = "subject", topic_keep_groups = NULL), tt)
  for (bad in list(NA, "yes", c(TRUE, TRUE), 1, logical(0))) {
    expect_error(
      topic_table(d, topic_cols = "subject", topic_keep_groups = bad),
      "`topic_keep_groups` must be a single TRUE or FALSE.",
      fixed = TRUE,
      class = "topictable_error_topic_keep_groups"
    )
  }
  tt_off <- topic_table(d, topic_cols = "subject", topic_keep_groups = FALSE)
  expect_identical(tt_off$options$topic$keep_groups, FALSE)
  parts <- typst_parts(typst_block_lines(tt_off))
  expect_identical(
    parts$call,
    c(.typst_topic_narrow_defs(), .typst_topic_call(0L, 1L, marked_lines = FALSE, asks = TRUE, rows = 3L, asked = "column", topic_keep = FALSE))
  )
  expect_false(any(grepl("topictable-topic-plan", parts$call, fixed = TRUE)))
})

test_that("resolve_typst_header_cols says so when every column is a topic column", {
  d <- data.frame(subject = "S1")
  expect_error(
    topic_table(d, topic_cols = "subject", header_cols = 1),
    regexp = "`header_cols` cannot be set on a table whose every column is a topic column",
    class = "topictable_error_header_cols"
  )
})

test_that("a text with nothing to show is blank, by one definition", {
  blank <- c("", " ", "	", "
", " ", "   ", "  ", "​")
  expect_identical(.is_blank_string(blank), rep(TRUE, length(blank)))
  expect_identical(.is_blank_string(c("a", " a ", " a", "-", "~", ".")), rep(FALSE, 6))
  expect_identical(.is_blank_string(character(0)), logical(0))
  expect_identical(.trim_blank(c(" a b ", " a b ", " ", "")), c("a b", "a b", "", ""))
  # The heading line, the mark and the caption all ask it: a no-break space
  # alone is a blank value and is refused as a mark or a caption.
  expect_identical(.typst_topic_pieces("Part", c("\u00a0", "S1"), labels = FALSE), c("(blank)", "S1"))
  d_blank <- data.frame(Part = "S1", v = 1)
  expect_error(
    topic_table(d_blank, "Part", topic_continued = "\u00a0"),
    "`topic_continued` must be NA or a single non-blank string.",
    fixed = TRUE,
    class = "topictable_error_topic_continued"
  )
  expect_identical(topic_table(d_blank, "Part", topic_continued = "\u00a0more\u00a0")$options$topic$continued, "more")
  expect_error(
    resolve_typst_caption("\u00a0"),
    "`caption` must have visible text; use NULL or NA for no caption.",
    fixed = TRUE,
    class = "topictable_error_caption"
  )
})

test_that("topic_table writes raw_cols columns as given and escapes the others", {
  d <- data.frame(Parameter = "r_sq", Name = "$r^2$")
  out <- typst_block_lines(topic_table(d, raw_cols = "Name"))
  expect_identical(out[7], "  [r\\_sq], [$r^2$],")
  expect_identical(typst_block_lines(topic_table(d))[7], "  [r\\_sq], [\\$r\\^2\\$],")
})

test_that("topic_table refuses duplicate column names, zero columns, and widths on all-topic tables", {
  dup <- data.frame(a = c("*1*", "*2*"), a = c("*3*", "*4*"), check.names = FALSE)
  expect_error(
    topic_table(dup),
    regexp = "`x` has duplicate column name\\(s\\): 'a'",
    class = "topictable_error_data_frame"
  )
  expect_error(
    topic_table(data.frame()),
    regexp = "`x` must have at least one column",
    class = "topictable_error_data_frame"
  )
  expect_error(
    topic_table(data.frame(g = c("A", "B")), topic_cols = "g", widths = character(0)),
    regexp = "`widths` cannot be set on a table whose every column is a topic column",
    class = "topictable_error_widths"
  )
  expect_error(
    resolve_typst_widths(data.frame(), character(0)),
    regexp = "`widths` cannot be set on a table whose every column is a topic column",
    class = "topictable_error_widths"
  )
})

test_that("topic_table writes blank topic values as empty cells in topictable-topic-values", {
  d <- data.frame(Subject = c("\u00a0", "\u00a0", "\u200b", "\u200b"), v = 1:4)
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "Subject")))
  expect_identical(parts$data[2:4], c("#let topictable-topic-values = (", "  ([], [],),", ")"))
})

test_that("topic_table groups NaN and NA together as one missing group in a numeric topic column", {
  d <- data.frame(g = c(1, NaN, NA), v = 1:3)
  parts <- typst_parts(typst_block_lines(topic_table(d, topic_cols = "g", topic_layout = "header", topic_continued = NA)))
  expect_identical(
    parts$data[5:12],
    c(
      "#let topictable-topic-pieces = (",
      "  ([1], [(missing)],),",
      ")",
      "#let topictable-topic-rows = (",
      "  (1, (0,), ([1],)),",
      "  (1, (1,), ([2],)),",
      "  (2, (1,), ([3],)),",
      ")"
    )
  )
})

test_that("topic_table refuses raw_cols columns that are not data columns", {
  d <- data.frame(subject = "S1", Name = "$x$")
  expect_error(
    topic_table(d, topic_cols = "subject", raw_cols = c("Name", "subject")),
    regexp = "not data columns: 'subject'",
    class = "topictable_error_raw_cols"
  )
  expect_error(
    topic_table(d, raw_cols = "missing"),
    regexp = "not data columns: 'missing'",
    class = "topictable_error_raw_cols"
  )
})

test_that("typst_figure_rules refuses options that are not figure options, and ignores them in `options`", {
  expect_error(typst_figure_rules(topic_layout = "auto"), class = "topictable_error_disallowed")
  expect_error(typst_figure_rules(page_limit = 2), class = "topictable_error_disallowed")
  expect_identical(typst_figure_rules(topictable_options(topic_layout = "auto")), typst_figure_rules())
})

test_that("date-times at midnight keep their time beside others that show one", {
  x <- as.POSIXct(c("2020-01-01 00:00:00", NA, "2020-01-01 10:30:15"), tz = "UTC")
  expect_identical(
    .typst_column_text(x),
    c("2020\\-01\\-01 00:00:00", "", "2020\\-01\\-01 10:30:15")
  )
  expect_identical(.typst_column_text(x[1]), "2020\\-01\\-01")
  expect_identical(.typst_column_text(x[0]), character(0))
  expect_identical(.typst_column_text(as.POSIXlt(x)), .typst_column_text(x))
})
