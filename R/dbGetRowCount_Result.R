#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResult <- function(res, ...) {
  glue_row_count(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResult", dbGetRowCount_KazamResult)
