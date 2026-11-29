#' @rdname DBI
#' @inheritParams DBI::dbBindArrow
#' @usage NULL
dbBindArrow_KazamResultArrow <- function(res, params, ...) {
  # `params` is an Arrow stream, which the store understands natively
  DBI::dbBindArrow(kazam_inner(res), params)
  invisible(res)
}
#' @rdname DBI
#' @export
setMethod("dbBindArrow", "KazamResultArrow", dbBindArrow_KazamResultArrow)
