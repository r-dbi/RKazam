#' @rdname DBI
#' @inheritParams methods::show
#' @usage NULL
show_KazamResult <- function(object) {
  cat("<KazamResult>\n")
  if (dbIsValid(object)) {
    cat("  SQL  ", object@statement, "\n", sep = "")
  } else {
    cat("  CLEARED\n")
  }
}
#' @rdname DBI
#' @export
setMethod("show", "KazamResult", show_KazamResult)
