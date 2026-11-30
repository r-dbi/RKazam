#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamConnection <- function(dbObj, obj, ...) {
  glue_connection_data_type(dbObj, obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", "KazamConnection", dbDataType_KazamConnection)
