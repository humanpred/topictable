test_that("topictable_color returns NULL for NULL and scalar NA", {
  expect_null(topictable_color(NULL))
  expect_null(topictable_color(NA))
  expect_null(topictable_color(NA_character_))
  expect_null(topictable_color(NA_real_))
  expect_null(topictable_color(NA_integer_))
  expect_null(topictable_color(NULL, alpha = 0.5))
  expect_null(topictable_color(NA, palette = "typst"))
})

test_that("topictable_color parses 3, 4, 6, and 8 digit hex strings", {
  expect_identical(as.character(topictable_color("#abc")), "#aabbccff")
  expect_identical(as.character(topictable_color("#ABC")), "#aabbccff")
  expect_identical(as.character(topictable_color("#abcd")), "#aabbccdd")
  expect_identical(as.character(topictable_color("#AbCd")), "#aabbccdd")
  expect_identical(as.character(topictable_color("#1f2937")), "#1f2937ff")
  expect_identical(as.character(topictable_color("#1F2937")), "#1f2937ff")
  expect_identical(as.character(topictable_color("#1f293780")), "#1f293780")
  expect_identical(as.character(topictable_color("#0074D933")), "#0074d933")

  col <- topictable_color("#1f2937")
  expect_s3_class(col, "topictable_color")
  expect_identical(attr(col, "input"), "#1f2937")
})

test_that("topictable_color resolves R named colors case-insensitively", {
  expect_identical(as.character(topictable_color("steelblue")), "#4682b4ff")
  expect_identical(as.character(topictable_color("SteelBlue")), "#4682b4ff")
  expect_identical(as.character(topictable_color("grey50")), "#7f7f7fff")
  expect_identical(as.character(topictable_color("firebrick")), "#b22222ff")
  expect_identical(as.character(topictable_color("white")), "#ffffffff")
  expect_identical(as.character(topictable_color("black")), "#000000ff")
})

test_that("topictable_color respects R-first auto palette and explicit palettes", {
  # Overlapping names resolve to R grDevices::colors() under palette = "auto" and "r".
  r_overlap <- c(
    red = "#ff0000ff",
    blue = "#0000ffff",
    green = "#00ff00ff",
    navy = "#000080ff",
    gray = "#bebebeff",
    orange = "#ffa500ff",
    yellow = "#ffff00ff",
    purple = "#a020f0ff",
    maroon = "#b03060ff"
  )
  for (nm in names(r_overlap)) {
    expect_identical(as.character(topictable_color(nm)), r_overlap[[nm]], info = nm)
    expect_identical(as.character(topictable_color(nm, palette = "auto")), r_overlap[[nm]], info = nm)
    expect_identical(as.character(topictable_color(nm, palette = "r")), r_overlap[[nm]], info = nm)
  }

  # Typst-only names work under "auto" and "typst", and error under "r".
  typst_only <- c(
    silver = "#ddddddff",
    aqua = "#7fdbffff",
    teal = "#39ccccff",
    eastern = "#239dadff",
    fuchsia = "#f012beff",
    olive = "#3d9970ff",
    lime = "#01ff70ff"
  )
  for (nm in names(typst_only)) {
    expect_identical(as.character(topictable_color(nm)), typst_only[[nm]], info = nm)
    expect_identical(as.character(topictable_color(toupper(nm))), typst_only[[nm]], info = nm)
    expect_identical(as.character(topictable_color(nm, palette = "typst")), typst_only[[nm]], info = nm)
    expect_error(
      topictable_color(nm, palette = "r"),
      class = "topictable_error_color"
    )
  }

  # All 18 Typst named colors resolve to Typst's sRGB palette under palette = "typst".
  typst_all <- c(
    black = "#000000ff",
    gray = "#aaaaaaff",
    silver = "#ddddddff",
    white = "#ffffffff",
    navy = "#001f3fff",
    blue = "#0074d9ff",
    aqua = "#7fdbffff",
    teal = "#39ccccff",
    eastern = "#239dadff",
    purple = "#b10dc9ff",
    fuchsia = "#f012beff",
    maroon = "#85144bff",
    red = "#ff4136ff",
    orange = "#ff851bff",
    yellow = "#ffdc00ff",
    olive = "#3d9970ff",
    green = "#2ecc40ff",
    lime = "#01ff70ff"
  )
  for (nm in names(typst_all)) {
    expect_identical(as.character(topictable_color(nm, palette = "typst")), typst_all[[nm]], info = nm)
  }

  # R-only names error under palette = "typst".
  expect_error(
    topictable_color("steelblue", palette = "typst"),
    class = "topictable_error_color"
  )
})

test_that("topictable_color parses Typst luma() grayscale strings", {
  expect_identical(as.character(topictable_color("luma(0)")), "#000000ff")
  expect_identical(as.character(topictable_color("luma(200)")), "#c8c8c8ff")
  expect_identical(as.character(topictable_color("luma(255)")), "#ffffffff")
  expect_identical(as.character(topictable_color("luma( 200 )")), "#c8c8c8ff")

  expect_identical(as.character(topictable_color("luma(0%)")), "#000000ff")
  expect_identical(as.character(topictable_color("luma(50%)")), "#808080ff")
  expect_identical(as.character(topictable_color("luma(100%)")), "#ffffffff")
  expect_identical(as.character(topictable_color("luma( 50 % )")), "#808080ff")
  expect_identical(as.character(topictable_color("luma(.5%)")), "#010101ff")
  expect_identical(as.character(topictable_color("luma(25.5%)")), "#414141ff")
})

test_that("topictable_color handles alpha overrides and existing color objects", {
  c1 <- topictable_color("steelblue", alpha = 0.15)
  expect_identical(as.character(c1), "#4682b426")
  expect_identical(attr(c1, "input"), "steelblue")

  expect_identical(as.character(topictable_color("#1f293780", alpha = 0)), "#1f293700")
  expect_identical(as.character(topictable_color("#1f293780", alpha = 1)), "#1f2937ff")
  expect_identical(as.character(topictable_color("#1f293780", alpha = NA)), "#1f293780")

  # Idempotent on existing topictable_color object; alpha updates opacity.
  expect_identical(topictable_color(c1), c1)
  c2 <- topictable_color(c1, alpha = 1)
  expect_identical(as.character(c2), "#4682b4ff")
  expect_identical(attr(c2, "input"), "steelblue")
})

test_that("topictable_color methods and Typst emission work", {
  named <- topictable_color("steelblue")
  expect_identical(as.character(named), "#4682b4ff")
  expect_null(attributes(as.character(named)))
  expect_identical(format(named), "#4682b4ff (\"steelblue\")")
  expect_output(ret <- print(named), "^#4682b4ff \\(\"steelblue\"\\)$")
  expect_identical(ret, named)

  hex <- topictable_color("#4682b4")
  expect_identical(format(hex), "#4682b4ff")
  expect_output(ret_hex <- print(hex), "^#4682b4ff$")
  expect_identical(ret_hex, hex)

  luma_col <- topictable_color("luma(50%)")
  expect_identical(format(luma_col), "#808080ff (\"luma(50%)\")")

  expect_identical(
    topictable:::.typst_color(topictable_color("steelblue", alpha = 0.15)),
    "rgb(\"#4682b426\")"
  )
})

test_that("topictable_color rejects invalid colors, alpha, palette, and injection", {
  bad_inputs <- list(
    "",
    "   ",
    "\u00a0",
    character(0),
    c("red", "blue"),
    123,
    TRUE,
    NaN,
    list("red"),
    factor("red"),
    "not_a_color",
    "#12",
    "#12345",
    "#1234567",
    "#123456789",
    "#ggg",
    "#gggggg",
    "#000000\"); #panic()",
    "red\"); #panic()",
    "luma()",
    "luma(-1)",
    "luma(256)",
    "luma(12.5)",
    "luma(-5%)",
    "luma(101%)",
    "luma(50%, 50%)",
    "luma(50%)\"); #panic()",
    "luma(\n50%)",
    structure("not-hex", class = "topictable_color"),
    structure(NA_character_, class = "topictable_color"),
    structure(c("#000000ff", "#ffffffff"), class = "topictable_color")
  )
  for (bad in bad_inputs) {
    expect_error(topictable_color(bad), class = "topictable_error_color")
    expect_error(topictable_color(bad), class = "topictable_error")
  }

  bad_alphas <- list(-0.01, 1.01, Inf, -Inf, NaN, "0.5", TRUE, c(0.1, 0.2), numeric(0))
  for (bad in bad_alphas) {
    expect_error(topictable_color("red", alpha = bad), class = "topictable_error_color")
  }

  bad_palettes <- list("rgb", "", NA_character_, c("r", "typst"), 1, NULL)
  for (bad in bad_palettes) {
    expect_error(topictable_color("red", palette = bad), class = "topictable_error_color")
  }
})
