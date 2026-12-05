#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamConnection <- function(dbObj, ...) {
  glue_connection_info(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamConnection", dbGetInfo_KazamConnection)
