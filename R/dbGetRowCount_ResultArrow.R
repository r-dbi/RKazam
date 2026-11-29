#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResultArrow <- function(res, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbGetRowCount(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResultArrow", dbGetRowCount_KazamResultArrow)
