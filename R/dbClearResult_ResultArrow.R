#' @rdname DBI
#' @inheritParams DBI::dbClearResult
#' @usage NULL
dbClearResult_KazamResultArrow <- function(res, ...) {
  # Both kinds of results share the glue's result state.
  glue_clear_result(res)
}
#' @rdname DBI
#' @export
setMethod("dbClearResult", "KazamResultArrow", dbClearResult_KazamResultArrow)
