#' @rdname DBI
#' @inheritParams DBI::dbSendQuery
#' @usage NULL
dbSendQueryArrow_KazamConnection <- function(conn, statement, ..., params = NULL, immediate = NULL) {
  # DBI has a default implementation that converts data frames to Arrow.
  # DuckDB supports Arrow natively, so we use that instead.
  kazam_send(conn, statement, params = params, is_statement = FALSE, arrow = TRUE)
}
#' @rdname DBI
# The generic has one argument in DBI 1.3.0 and two in later versions,
# this alias satisfies R CMD check for both
#' @aliases dbSendQueryArrow,KazamConnection-method
#' @export
setMethod("dbSendQueryArrow", "KazamConnection", dbSendQueryArrow_KazamConnection)
