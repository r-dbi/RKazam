#' @rdname DBI
#' @inheritParams DBI::dbFetchArrowChunk
#' @usage NULL
dbFetchArrowChunk_KazamResultArrow <- function(res, ...) {
  # The next chunk of rows, as one array: see glue_fetch_arrow_chunk().
  glue_fetch_arrow_chunk(res)
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrowChunk", "KazamResultArrow", dbFetchArrowChunk_KazamResultArrow)
