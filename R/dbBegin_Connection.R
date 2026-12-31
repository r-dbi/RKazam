#' @rdname DBI
#' @inheritParams DBI::dbBegin
#' @usage NULL
dbBegin_KazamConnection <- function(conn, ...) {
  glue_begin(conn)
}
#' @rdname DBI
#' @export
setMethod("dbBegin", "KazamConnection", dbBegin_KazamConnection)
