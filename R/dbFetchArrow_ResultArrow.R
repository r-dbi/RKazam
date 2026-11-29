#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetchArrow_KazamResultArrow <- function(res, ...) {
  # A stream of all remaining rows, straight from the store
  DBI::dbFetchArrow(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbFetchArrow", "KazamResultArrow", dbFetchArrow_KazamResultArrow)
