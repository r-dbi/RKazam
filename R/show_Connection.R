#' @rdname DBI
#' @inheritParams methods::show
#' @usage NULL
show_KazamConnection <- function(object) {
  cat("<KazamConnection>\n")
  if (dbIsValid(object)) {
    cat("  Path: ", object@dbname, "\n", sep = "")
  } else {
    cat("  DISCONNECTED\n")
  }
}
#' @rdname DBI
#' @export
setMethod("show", "KazamConnection", show_KazamConnection)
