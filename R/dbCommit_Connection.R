#' @rdname DBI
#' @inheritParams DBI::dbCommit
#' @usage NULL
dbCommit_KazamConnection <- function(conn, ...) {
  glue_commit(conn)
}
#' @rdname DBI
#' @export
setMethod("dbCommit", "KazamConnection", dbCommit_KazamConnection)
