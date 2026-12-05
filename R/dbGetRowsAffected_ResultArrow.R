#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResultArrow <- function(res, ...) {
  testthat::skip("Not yet implemented: dbGetRowsAffected(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResultArrow", dbGetRowsAffected_KazamResultArrow)
