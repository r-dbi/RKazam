#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResult <- function(res, ...) {
  glue_rows_affected(res)
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResult", dbGetRowsAffected_KazamResult)
