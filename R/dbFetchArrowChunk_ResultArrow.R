#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetchArrowChunk_KazamResultArrow <- function(res, ...) {
  # One chunk of rows, straight from the store
  DBI::dbFetchArrowChunk(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrowChunk", "KazamResultArrow", dbFetchArrowChunk_KazamResultArrow)
