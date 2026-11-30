#' @rdname DBI
#' @section dbGetInfo() for the driver:
#' A driver has no engine: its `client.version` is that of the client
#' of the default engine, the version of the duckdb package.
#' A connection's `db.version` is that of its own engine.
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamDriver <- function(dbObj, ...) {
  glue_driver_info(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamDriver", dbGetInfo_KazamDriver)
