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
# The generic dispatches on `conn` and `statement`, so roxygen2 names this method
# `KazamConnection,ANY`, but R registers it as `KazamConnection`:
# both aliases keep R CMD check from calling the method undocumented.
#' @aliases dbSendQueryArrow,KazamConnection-method
#' @export
setMethod("dbSendQueryArrow", "KazamConnection", dbSendQueryArrow_KazamConnection)
