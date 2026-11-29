#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResultArrow <- function(res, ...) {
  kazam_inner(res)
  # Arrow results come from queries, which never affect rows
  0L
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResultArrow", dbGetRowsAffected_KazamResultArrow)
