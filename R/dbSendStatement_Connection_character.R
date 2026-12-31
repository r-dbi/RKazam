#' @rdname DBI
#' @inheritParams DBI::dbSendStatement
#' @usage NULL
dbSendStatement_KazamConnection_character <- function(conn, statement, ..., params = NULL) {
  if (!is.character(statement) || length(statement) != 1 || is.na(statement)) {
    stop("`statement` must be a single string.", call. = FALSE)
  }
  KazamResult(
    connection = conn,
    statement = statement,
    state = glue_send_query(conn, statement, params)
  )
}
#' @rdname DBI
#' @export
setMethod("dbSendStatement", c("KazamConnection", "character"), dbSendStatement_KazamConnection_character)
