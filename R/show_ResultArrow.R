#' @rdname DBI
#' @inheritParams methods::show
#' @usage NULL
show_KazamResultArrow <- function(object) {
  cat("<KazamResultArrow>\n")
  if (dbIsValid(object)) {
    cat("  SQL  ", object@statement, "\n", sep = "")
  } else {
    cat("  CLEARED\n")
  }
}
#' @rdname DBI
#' @export
setMethod("show", "KazamResultArrow", show_KazamResultArrow)
