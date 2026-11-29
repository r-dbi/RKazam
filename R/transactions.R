# Runs a transaction command in the store and updates the transaction state
kazam_transaction <- function(conn, sql, expect_open, in_transaction) {
  store <- kazam_store(conn)
  if (conn@state$in_transaction != expect_open) {
    if (expect_open) {
      stop("No transaction is open, call `dbBegin()` first.", call. = FALSE)
    } else {
      stop("A transaction is already open, nested transactions are not supported.", call. = FALSE)
    }
  }
  DBI::dbExecute(store, sql)
  conn@state$in_transaction <- in_transaction
  invisible(TRUE)
}
