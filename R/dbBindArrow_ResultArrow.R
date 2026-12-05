#' @rdname DBI
#' @inheritParams DBI::dbBindArrow
#' @usage NULL
dbBindArrow_KazamResultArrow <- function(res, params, ...) {
  # TODO: Implement
  testthat::skip("Not yet implemented: dbBindArrow(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbBindArrow", "KazamResultArrow", dbBindArrow_KazamResultArrow)
