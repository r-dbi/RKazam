#' @rdname DBI
#' @inheritParams DBI::dbBegin
#' @usage NULL
dbBegin_KazamConnection <- function(conn, ...) {
  kazam_transaction(conn, "BEGIN TRANSACTION", expect_open = FALSE, in_transaction = TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbBegin", "KazamConnection", dbBegin_KazamConnection)
