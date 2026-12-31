#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamDriver_list <- function(dbObj, obj, ...) {
  # https://github.com/r-dbi/DBI/issues/70
  # Lists and data frames dispatch here, the glue handles both.
  glue_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", c("KazamDriver", "list"), dbDataType_KazamDriver_list)
