#' @rdname DBI
#' @inheritParams DBI::dbBind
#' @usage NULL
dbBind_KazamResultArrow <- function(res, params, ...) {
  # TODO: Implement, remove skip() call
  testthat::skip("Not yet implemented: dbBind(ResultArrow)")
}
#' @rdname DBI
#' @export
setMethod("dbBind", "KazamResultArrow", dbBind_KazamResultArrow)
