#' @rdname DBI
#' @inheritParams DBI::dbBind
#' @usage NULL
dbBind_KazamResultArrow <- function(res, params, ...) {
  glue_bind(res, params)
}
#' @rdname DBI
#' @export
setMethod("dbBind", "KazamResultArrow", dbBind_KazamResultArrow)
