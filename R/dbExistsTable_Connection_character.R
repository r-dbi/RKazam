#' @rdname DBI
#' @inheritParams DBI::dbExistsTable
#' @usage NULL
dbExistsTable_KazamConnection_character <- function(conn, name, ...) {
  name <- kazam_table_name(conn, name)
  # Look the table up in the catalog rather than querying it:
  # a failing query would hide other errors, such as a closed connection.
  length(kazam_list_tables(conn, table = name$table, schema = name$schema)) > 0L
}
#' @rdname DBI
#' @export
setMethod("dbExistsTable", c("KazamConnection", "character"), dbExistsTable_KazamConnection_character)
