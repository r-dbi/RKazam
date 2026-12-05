#' @rdname DBI
#' @inheritParams DBI::dbBind
#' @usage NULL
dbBind_KazamResult <- function(res, params, ...) {
  glue_bind(res, params)
}
#' @rdname DBI
#' @export
setMethod("dbBind", "KazamResult", dbBind_KazamResult)
