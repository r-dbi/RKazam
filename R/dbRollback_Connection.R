#' @rdname DBI
#' @inheritParams DBI::dbRollback
#' @usage NULL
dbRollback_KazamConnection <- function(conn, ...) {
  glue_rollback(conn)
}
#' @rdname DBI
#' @export
setMethod("dbRollback", "KazamConnection", dbRollback_KazamConnection)
