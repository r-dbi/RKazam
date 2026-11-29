#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetchArrowChunk_KazamResultArrow <- function(res, ...) {
  testthat::skip("Not yet implemented: dbFetchArrowChunk(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrowChunk", "KazamResultArrow", dbFetchArrowChunk_KazamResultArrow)
