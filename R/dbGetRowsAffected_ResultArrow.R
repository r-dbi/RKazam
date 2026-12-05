#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResultArrow <- function(res, ...) {
  glue_rows_affected(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResultArrow", dbGetRowsAffected_KazamResultArrow)
