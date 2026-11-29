#' @rdname DBI
#' @inheritParams DBI::dbListFields
#' @usage NULL
dbListFields_KazamConnection_character <- function(conn, name, ...) {
  kazam_table_name(conn, name)
  # A query that returns no rows still has columns.
  # It fails for a table that doesn't exist.
  sql <- paste0("SELECT * FROM ", dbQuoteIdentifier(conn, name), " WHERE 0 = 1")
  names(dbGetQuery(conn, sql))
}
#' @rdname DBI
#' @export
setMethod("dbListFields", c("KazamConnection", "character"), dbListFields_KazamConnection_character)
