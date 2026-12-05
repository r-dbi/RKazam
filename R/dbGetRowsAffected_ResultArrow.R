#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResultArrow <- function(res, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbGetRowsAffected(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResultArrow", dbGetRowsAffected_KazamResultArrow)
