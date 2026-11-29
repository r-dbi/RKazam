#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetchArrowChunk_KazamResultArrow <- function(res, ...) {
  # TODO: Implement as needed, or remove (default DBI implementation exists)
  testthat::skip("Not yet implemented: dbFetchArrowChunk(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrowChunk", "KazamResultArrow", dbFetchArrowChunk_KazamResultArrow)
