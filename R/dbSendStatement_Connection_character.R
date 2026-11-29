#' @rdname DBI
#' @inheritParams DBI::dbSendStatement
#' @usage NULL
dbSendStatement_KazamConnection_character <- function(conn, statement, ..., params = NULL, immediate = NULL) {
  kazam_send(conn, statement, params = params, is_statement = TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbSendStatement", c("KazamConnection", "character"), dbSendStatement_KazamConnection_character)
