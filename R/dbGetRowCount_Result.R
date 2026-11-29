#' @rdname DBI
#' @inheritParams DBI::dbGetRowCount
#' @usage NULL
dbGetRowCount_KazamResult <- function(res, ...) {
  kazam_inner(res)
  # Counted by dbFetch()
  res@state$rows_fetched
}
#' @rdname DBI
#' @export
setMethod("dbGetRowCount", "KazamResult", dbGetRowCount_KazamResult)
