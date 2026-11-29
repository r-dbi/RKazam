#' @rdname DBI
#' @inheritParams DBI::dbHasCompleted
#' @usage NULL
dbHasCompleted_KazamResult <- function(res, ...) {
  # Only the store knows if there are more rows
  DBI::dbHasCompleted(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbHasCompleted", "KazamResult", dbHasCompleted_KazamResult)
