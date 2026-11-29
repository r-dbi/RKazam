#' @rdname DBI
#' @inheritParams DBI::dbSendQuery
#' @param immediate Ignored, SQLite does not distinguish between
#'   direct and prepared execution.
#' @usage NULL
dbSendQuery_KazamConnection_character <- function(conn, statement, ..., params = NULL, immediate = NULL) {
  kazam_send(conn, statement, params = params, is_statement = FALSE)
}
#' @rdname DBI
#' @export
setMethod("dbSendQuery", c("KazamConnection", "character"), dbSendQuery_KazamConnection_character)
