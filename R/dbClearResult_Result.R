#' @rdname DBI
#' @inheritParams DBI::dbClearResult
#' @usage NULL
dbClearResult_KazamResult <- function(res, ...) {
  kazam_clear(res)
}
#' @rdname DBI
#' @export
setMethod("dbClearResult", "KazamResult", dbClearResult_KazamResult)
