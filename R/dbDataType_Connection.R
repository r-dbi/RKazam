#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamConnection <- function(dbObj, obj, ...) {
  # The SQL types do not depend on the connection,
  # so the connection answers like the driver does.
  glue_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", "KazamConnection", dbDataType_KazamConnection)
