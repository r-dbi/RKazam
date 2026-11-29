#' @rdname DBI
#' @inheritParams DBI::dbDataType
#' @usage NULL
dbDataType_KazamDriver_list <- function(dbObj, obj, ...) {
  # Lists of raw vectors are blobs.
  # A separate method is needed because DBI defines one for lists,
  # see https://github.com/r-dbi/DBI/issues/70.
  kazam_data_type(obj)
}
#' @rdname DBI
#' @export
setMethod("dbDataType", c("KazamDriver", "list"), dbDataType_KazamDriver_list)
