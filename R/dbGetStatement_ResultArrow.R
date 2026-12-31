#' @rdname DBI
#' @inheritParams DBI::dbGetStatement
#' @usage NULL
dbGetStatement_KazamResultArrow <- function(res, ...) {
  glue_get_statement(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetStatement", "KazamResultArrow", dbGetStatement_KazamResultArrow)
