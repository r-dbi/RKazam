#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamResultArrow <- function(dbObj, ...) {
  # The default method in DBI expects a `result` slot,
  # which only DBI's own Arrow results have
  glue_result_info(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamResultArrow", dbGetInfo_KazamResultArrow)
