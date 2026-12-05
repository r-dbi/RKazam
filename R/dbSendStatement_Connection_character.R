#' @rdname DBI
#' @inheritParams DBI::dbSendStatement
#' @usage NULL
dbSendStatement_KazamConnection_character <- function(conn, statement, ..., params = NULL) {
  if (!is.null(params)) {
    # TODO: Implement parameter binding
    testthat::skip("Not yet implemented: dbSendStatement(params = )")
  }

  if (!is.character(statement) || length(statement) != 1 || is.na(statement)) {
    stop("`statement` must be a single string.", call. = FALSE)
  }
  KazamResult(
    connection = conn,
    statement = statement,
    state = glue_send_query(conn, statement)
  )
}
#' @rdname DBI
#' @export
setMethod("dbSendStatement", c("KazamConnection", "character"), dbSendStatement_KazamConnection_character)
