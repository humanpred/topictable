chrome_path <- function() {
  found <- Sys.which(c("google-chrome", "google-chrome-stable", "chromium", "chromium-browser"))
  unname(found[nzchar(found)])
}

# Skip where there is no Chrome. The CI job that has it sets
# TOPICTABLE_CHROME=true, so that it cannot pass by skipping.
skip_browser_tests <- function() {
  skip_on_cran()
  found <- length(chrome_path()) > 0L && requireNamespace("pdftools", quietly = TRUE)
  if (!found && identical(Sys.getenv("TOPICTABLE_CHROME"), "true")) {
    stop("TOPICTABLE_CHROME is set, but Chrome or pdftools is missing.")
  }
  skip_if_not(found, "Chrome is not available")
}

# Open a page in Chrome.
#
# @param body Lines of HTML for the page's body.
# @param script JavaScript that returns a string to read back, or `NULL` to
#   print the page to a PDF file.
# @param css Lines of CSS for the page.
# @returns The string, or the text of each page of the PDF file.
run_chrome <- function(body, script = NULL, css = character(0)) {
  dir <- tempfile("html")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE))
  page <- file.path(dir, "p.html")
  pdf <- file.path(dir, "p.pdf")
  writeLines(enc2utf8(c(
    "<!DOCTYPE html><html><head><meta charset=\"utf-8\"><style>body { font: 16px sans-serif; margin: 0 }", css,
    "</style></head><body>", body,
    if (!is.null(script)) {
      c("<script>document.body.dataset.result = (() => {", script, "})();</script>")
    },
    "</body></html>"
  )), page, useBytes = TRUE)
  out <- system2(chrome_path()[[1L]], c(
    "--headless", "--no-sandbox", "--disable-gpu", "--disable-dev-shm-usage", "--window-size=1000,600",
    shQuote(paste0("--user-data-dir=", file.path(dir, "profile"))),
    if (is.null(script)) c("--no-pdf-header-footer", shQuote(paste0("--print-to-pdf=", pdf))) else "--dump-dom",
    shQuote(paste0("file://", page))
  ), stdout = TRUE, stderr = FALSE)
  if (is.null(script)) {
    return(pdftools::pdf_text(pdf))
  }
  sub(".*data-result=\"([^\"]*)\".*", "\\1", grep("data-result=\"", out, value = TRUE)[[1L]])
}
