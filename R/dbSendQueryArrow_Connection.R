#' @rdname DBI
#' @inheritParams DBI::dbSendQueryArrow
#' @usage NULL
dbSendQueryArrow_KazamConnection <- function(conn, statement, ..., params = NULL) {
  if (!is.null(params)) {
    # TODO: Implement parameter binding
    testthat::skip("Not yet implemented: dbSendQueryArrow(params = )")
  }

  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbSendQueryArrow()")
  KazamResultArrow(connection = conn, statement = statement)
}
#' @rdname DBI
#' @export
setMethod("dbSendQueryArrow", "KazamConnection", dbSendQueryArrow_KazamConnection)
