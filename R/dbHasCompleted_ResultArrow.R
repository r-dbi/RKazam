#' @rdname DBI
#' @inheritParams DBI::dbHasCompleted
#' @usage NULL
dbHasCompleted_KazamResultArrow <- function(res, ...) {
  DBI::dbHasCompleted(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbHasCompleted", "KazamResultArrow", dbHasCompleted_KazamResultArrow)
