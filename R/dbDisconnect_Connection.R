#' @rdname DBI
#' @inheritParams DBI::dbDisconnect
#' @usage NULL
dbDisconnect_KazamConnection <- function(conn, ...) {
  if (!dbIsValid(conn)) {
    warning("Connection already closed.", call. = FALSE)
  }

  # Clean up even after the warning: a connection may be invalid
  # because the server has ended its session while the client still holds a handle.
  glue_disconnect(conn)
  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbDisconnect", "KazamConnection", dbDisconnect_KazamConnection)
