#' @rdname DBI
#' @inheritParams methods::show
#' @usage NULL
show_KazamConnection <- function(object) {
  cat("<KazamConnection>\n")
  cat("  dbname: ", object@dbname, "\n", sep = "")
}
#' @rdname DBI
#' @export
setMethod("show", "KazamConnection", show_KazamConnection)
