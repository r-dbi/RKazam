#' @rdname DBI
#' @inheritParams DBI::dbListTables
#' @usage NULL
dbListTables_KazamConnection <- function(conn, ...) {
  glue_list_tables(conn)
}
#' @rdname DBI
#' @export
setMethod("dbListTables", "KazamConnection", dbListTables_KazamConnection)
