#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamConnection <- function(dbObj, ...) {
  glue_connection_is_valid(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamConnection", dbIsValid_KazamConnection)
