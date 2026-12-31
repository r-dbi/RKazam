#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamDriver <- function(dbObj, ...) {
  glue_driver_is_valid(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamDriver", dbIsValid_KazamDriver)
