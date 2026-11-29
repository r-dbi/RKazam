#' @rdname DBI
#' @inheritParams DBI::dbHasCompleted
#' @usage NULL
dbHasCompleted_KazamResultArrow <- function(res, ...) {
  testthat::skip("Not yet implemented: dbHasCompleted(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbHasCompleted", "KazamResultArrow", dbHasCompleted_KazamResultArrow)
