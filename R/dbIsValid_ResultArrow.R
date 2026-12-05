#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResultArrow <- function(dbObj, ...) {
  testthat::skip("Not yet implemented: dbIsValid(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResultArrow", dbIsValid_KazamResultArrow)
