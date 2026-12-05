#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamResultArrow <- function(dbObj, ...) {
  # The default method in DBI expects a `result` slot,
  # which only DBI's own Arrow results have

  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbGetInfo(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamResultArrow", dbGetInfo_KazamResultArrow)
