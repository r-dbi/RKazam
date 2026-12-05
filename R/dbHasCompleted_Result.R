#' @rdname DBI
#' @inheritParams DBI::dbHasCompleted
#' @usage NULL
dbHasCompleted_KazamResult <- function(res, ...) {
  glue_has_completed(res)
}
#' @rdname DBI
#' @export
setMethod("dbHasCompleted", "KazamResult", dbHasCompleted_KazamResult)
