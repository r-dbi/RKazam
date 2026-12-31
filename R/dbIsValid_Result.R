#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResult <- function(dbObj, ...) {
  glue_result_is_valid(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResult", dbIsValid_KazamResult)
