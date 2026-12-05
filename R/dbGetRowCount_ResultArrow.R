#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResultArrow <- function(res, ...) {
  glue_row_count(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResultArrow", dbGetRowCount_KazamResultArrow)
