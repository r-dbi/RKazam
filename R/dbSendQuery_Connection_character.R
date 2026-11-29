#' @rdname DBI
#' @inheritParams DBI::dbSendQuery
#' @usage NULL
dbSendQuery_KazamConnection_character <- function(conn, statement, ..., params = NULL) {
  if (!is.null(params)) {
    # TODO: Implement parameter binding
    testthat::skip("Not yet implemented: dbSendQuery(params = )")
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
setMethod("dbSendQuery", c("KazamConnection", "character"), dbSendQuery_KazamConnection_character)
