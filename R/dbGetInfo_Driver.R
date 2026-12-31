#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamDriver <- function(dbObj, ...) {
  glue_driver_info(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamDriver", dbGetInfo_KazamDriver)
