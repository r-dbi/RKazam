#' @rdname DBI
#' @param value A data frame; for the methods with Arrow in their name,
#'   an Arrow array stream or an object that nanoarrow can convert to one.
#' @usage NULL
dbWriteTableArrow_KazamConnection <- function(conn, name, value, ...) {
  # DBI's method removes, creates, and fills the table one after the other:
  # as in dbWriteTable(), a failure must not leave anything half done.
  glue_with_transaction(
    conn,
    getMethod("dbWriteTableArrow", "DBIConnection", asNamespace("DBI"))(conn, name, value, ...)
  )
  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbWriteTableArrow", "KazamConnection", dbWriteTableArrow_KazamConnection)
