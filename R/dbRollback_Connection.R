#' @rdname DBI
#' @inheritParams DBI::dbRollback
#' @usage NULL
dbRollback_KazamConnection <- function(conn, ...) {
  kazam_transaction(conn, "ROLLBACK", expect_open = TRUE, in_transaction = FALSE)
}
#' @rdname DBI
#' @export
setMethod("dbRollback", "KazamConnection", dbRollback_KazamConnection)
