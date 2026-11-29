#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamResult <- function(dbObj, ...) {
  inner <- dbObj@state$inner
  # The inner result is `NULL` after dbClearResult(),
  # and invalid after the connection has been closed.
  !is.null(inner) && DBI::dbIsValid(inner)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamResult", dbIsValid_KazamResult)
