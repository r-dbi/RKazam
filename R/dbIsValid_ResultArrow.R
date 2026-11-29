#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResultArrow <- function(dbObj, ...) {
  inner <- dbObj@state$inner
  !is.null(inner) && DBI::dbIsValid(inner)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResultArrow", dbIsValid_KazamResultArrow)
