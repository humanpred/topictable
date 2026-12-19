# Signal a classed error from topictable.
#
# @param message A single string describing the error.
# @param class The suffix for the specific error class
#   (`topictable_error_<class>`).
# @keywords internal
topictable_abort <- function(message, class) {
  stop(structure(
    class = c(paste0("topictable_error_", class), "topictable_error", "error", "condition"),
    list(message = message, call = NULL)
  ))
}
