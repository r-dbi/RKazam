#' @rdname DBI
#' @param fail_if_missing If `FALSE`, `dbRemoveTable()` succeeds if the
#'   table doesn't exist.
#' @inheritParams DBI::dbRemoveTable
#' @usage NULL
dbRemoveTable_KazamConnection_character <- function(conn, name, ...,
                                                    temporary = FALSE,
                                                    fail_if_missing = TRUE) {
  kazam_table_name(conn, name)
  name <- dbQuoteIdentifier(conn, name)

  # DuckDB has no DROP TEMPORARY TABLE,
  # temporary tables live in the `temp` catalog instead
  if (temporary) {
    name <- paste0("temp.main.", name)
  }
  sql <- paste0(
    "DROP TABLE ",
    if (!fail_if_missing) "IF EXISTS ",
    name
  )

  dbExecute(conn, sql)

  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbRemoveTable", c("KazamConnection", "character"), dbRemoveTable_KazamConnection_character)
