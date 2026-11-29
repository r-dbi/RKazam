#' @rdname DBI
#' @inheritParams DBI::dbGetStatement
#' @usage NULL
dbGetStatement_KazamResultArrow <- function(res, ...) {
  kazam_inner(res)
  res@statement
}
#' @rdname DBI
#' @export
setMethod("dbGetStatement", "KazamResultArrow", dbGetStatement_KazamResultArrow)
