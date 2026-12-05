#' @rdname DBI
#' @inheritParams DBI::dbGetStatement
#' @usage NULL
dbGetStatement_KazamResultArrow <- function(res, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbGetStatement(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetStatement", "KazamResultArrow", dbGetStatement_KazamResultArrow)
