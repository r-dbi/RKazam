#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResultArrow <- function(res, ...) {
  # Arrow data is fetched by the store, which counts the rows
  DBI::dbGetRowCount(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResultArrow", dbGetRowCount_KazamResultArrow)
