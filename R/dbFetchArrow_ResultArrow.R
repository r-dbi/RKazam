#' @rdname DBI
#' @inheritParams DBI::dbFetchArrow
#' @usage NULL
dbFetchArrow_KazamResultArrow <- function(res, ...) {
  # All remaining rows, as one stream: see glue_fetch_arrow().
  glue_fetch_arrow(res)
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrow", "KazamResultArrow", dbFetchArrow_KazamResultArrow)
