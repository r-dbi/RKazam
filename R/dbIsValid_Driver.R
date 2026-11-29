#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamDriver <- function(dbObj, ...) {
  # The driver holds no resources, it is always valid.
  TRUE
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamDriver", dbIsValid_KazamDriver)
