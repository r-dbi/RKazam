#' @rdname DBI
#' @inheritParams DBI::dbClearResult
#' @usage NULL
dbClearResult_KazamResultArrow <- function(res, ...) {
  kazam_clear(res)
}
#' @rdname DBI
#' @export
setMethod("dbClearResult", "KazamResultArrow", dbClearResult_KazamResultArrow)
