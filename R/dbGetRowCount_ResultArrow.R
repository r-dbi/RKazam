#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResultArrow <- function(res, ...) {
  testthat::skip("Not yet implemented: dbGetRowCount(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResultArrow", dbGetRowCount_KazamResultArrow)
