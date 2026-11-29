#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamDriver <- function(dbObj, obj, ...) {
  glue_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", "KazamDriver", dbDataType_KazamDriver)
