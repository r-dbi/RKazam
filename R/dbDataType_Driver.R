#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamDriver <- function(dbObj, obj, ...) {
  # The default method in DBI returns SQL-92 types,
  # we return the types that the SQLite store understands.
  kazam_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", "KazamDriver", dbDataType_KazamDriver)
