#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResultArrow <- function(dbObj, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbIsValid(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResultArrow", dbIsValid_KazamResultArrow)
