#' @rdname DBI
#' @inheritParams DBI::dbFetchArrowChunk
#' @usage NULL
dbFetchArrowChunk_KazamResultArrow <- function(res, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbFetchArrowChunk(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrowChunk", "KazamResultArrow", dbFetchArrowChunk_KazamResultArrow)
