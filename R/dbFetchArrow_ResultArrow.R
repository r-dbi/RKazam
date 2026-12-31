#' @rdname DBI
#' @inheritParams DBI::dbFetchArrow
#' @usage NULL
dbFetchArrow_KazamResultArrow <- function(res, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbFetchArrow(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrow", "KazamResultArrow", dbFetchArrow_KazamResultArrow)
