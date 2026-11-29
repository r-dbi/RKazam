#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamConnection <- function(dbObj, obj, ...) {
  # Same mapping as for the driver.
  # A back end that supports several database versions with different types
  # would consult the connection here.
  kazam_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", "KazamConnection", dbDataType_KazamConnection)
