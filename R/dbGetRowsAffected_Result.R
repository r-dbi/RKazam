#' @rdname DBI
#' @inheritParams DBI::dbGetRowsAffected
#' @usage NULL
dbGetRowsAffected_KazamResult <- function(res, ...) {
  inner <- kazam_inner(res)
  # Queries never affect rows
  if (!res@state$is_statement) {
    return(0L)
  }
  DBI::dbGetRowsAffected(inner)
}
#' @rdname DBI
#' @export
setMethod("dbGetRowsAffected", "KazamResult", dbGetRowsAffected_KazamResult)
