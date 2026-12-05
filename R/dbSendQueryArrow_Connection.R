#' @rdname DBI
#' @inheritParams DBI::dbSendQueryArrow
#' @usage NULL
dbSendQueryArrow_KazamConnection <- function(conn, statement, ..., params = NULL) {
  if (!is.character(statement) || length(statement) != 1 || is.na(statement)) {
    stop("`statement` must be a single string.", call. = FALSE)
  }
  # The query runs exactly as for dbSendQuery(), including binding `params`:
  # only the way the rows are fetched differs, see dbFetchArrow().
  KazamResultArrow(
    connection = conn,
    statement = statement,
    state = glue_send_query(conn, statement, params)
  )
}
#' @rdname DBI
#' @export
setMethod("dbSendQueryArrow", "KazamConnection", dbSendQueryArrow_KazamConnection)
