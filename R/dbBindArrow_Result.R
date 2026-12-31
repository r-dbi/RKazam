#' @rdname DBI
#' @inheritParams DBI::dbBindArrow
#' @usage NULL
dbBindArrow_KazamResult <- function(res, params, ...) {
  # DBI's method would convert 64-bit integers to doubles without a warning.
  glue_bind_arrow(res, params)
}
#' @rdname DBI
#' @export
setMethod("dbBindArrow", "KazamResult", dbBindArrow_KazamResult)
