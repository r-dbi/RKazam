#' @rdname DBI
#' @inheritParams DBI::dbClearResult
#' @usage NULL
dbClearResult_KazamResult <- function(res, ...) {
  glue_clear_result(res)
}
#' @rdname DBI
#' @export
setMethod("dbClearResult", "KazamResult", dbClearResult_KazamResult)
