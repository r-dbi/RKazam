#' @rdname DBI
#' @inheritParams DBI::dbBindArrow
#' @usage NULL
dbBindArrow_KazamResultArrow <- function(res, params, ...) {
  glue_bind_arrow(res, params)
}
#' @rdname DBI
#' @export
setMethod("dbBindArrow", "KazamResultArrow", dbBindArrow_KazamResultArrow)
