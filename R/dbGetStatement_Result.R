#' @rdname DBI
#' @inheritParams DBI::dbGetStatement
#' @usage NULL
dbGetStatement_KazamResult <- function(res, ...) {
  kazam_inner(res)
  res@statement
}
#' @rdname DBI
#' @export
setMethod("dbGetStatement", "KazamResult", dbGetStatement_KazamResult)
