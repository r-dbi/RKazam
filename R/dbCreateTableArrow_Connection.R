#' @rdname DBI
#' @usage NULL
dbCreateTableArrow_KazamConnection <- function(conn, name, value, ..., temporary = FALSE) {
  # DBI's method would create a DOUBLE column for 64-bit integers.
  dbCreateTable(conn, name, glue_arrow_fields(value), ..., temporary = temporary)
}
#' @rdname DBI
#' @export
setMethod("dbCreateTableArrow", "KazamConnection", dbCreateTableArrow_KazamConnection)
