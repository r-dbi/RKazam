#' @rdname DBI
#' @inheritParams DBI::dbHasCompleted
#' @usage NULL
dbHasCompleted_KazamResultArrow <- function(res, ...) {
  glue_has_completed(res)
}
#' @rdname DBI
#' @export
setMethod("dbHasCompleted", "KazamResultArrow", dbHasCompleted_KazamResultArrow)
