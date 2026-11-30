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
# The generic dispatches on `conn` and `statement`, as dbSendQuery() does.
# With `statement` left as ANY, the name roxygen2 gives the method in the docs
# would depend on whether duckdb is loaded when it runs
# (`KazamConnection,ANY` or `KazamConnection`), and R registers it as `KazamConnection`.
# A class for `statement` gives one name everywhere.
#' @export
setMethod("dbSendQueryArrow", c("KazamConnection", "character"), dbSendQueryArrow_KazamConnection)
