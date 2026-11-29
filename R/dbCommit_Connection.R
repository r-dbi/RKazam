#' @rdname DBI
#' @inheritParams DBI::dbCommit
#' @usage NULL
dbCommit_KazamConnection <- function(conn, ...) {
  kazam_transaction(conn, "COMMIT", expect_open = TRUE, in_transaction = FALSE)
}
#' @rdname DBI
#' @export
setMethod("dbCommit", "KazamConnection", dbCommit_KazamConnection)
