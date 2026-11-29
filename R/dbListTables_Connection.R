#' @rdname DBI
#' @inheritParams DBI::dbListTables
#' @usage NULL
dbListTables_KazamConnection <- function(conn, ...) {
  # The store's catalog knows the tables,
  # a back end without one would need to keep track itself.
  kazam_list_tables(conn)
}
#' @rdname DBI
#' @export
setMethod("dbListTables", "KazamConnection", dbListTables_KazamConnection)
