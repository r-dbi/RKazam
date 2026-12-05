#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResultArrow <- function(dbObj, ...) {
  glue_result_is_valid(dbObj)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResultArrow", dbIsValid_KazamResultArrow)
