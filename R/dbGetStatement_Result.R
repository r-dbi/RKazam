#' @rdname DBI
#' @inheritParams DBI::dbGetStatement
#' @usage NULL
dbGetStatement_KazamResult <- function(res, ...) {
  glue_get_statement(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetStatement", "KazamResult", dbGetStatement_KazamResult)
