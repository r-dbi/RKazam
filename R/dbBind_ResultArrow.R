#' @rdname DBI
#' @inheritParams DBI::dbBind
#' @usage NULL
dbBind_KazamResultArrow <- function(res, params, ...) {
  inner <- kazam_inner(res)
  DBI::dbBind(inner, kazam_bind_params(params))
  invisible(res)
}
#' @rdname DBI
#' @export
setMethod("dbBind", "KazamResultArrow", dbBind_KazamResultArrow)
