#' @rdname DBI
#' @inheritParams DBI::dbDisconnect
#' @usage NULL
dbDisconnect_KazamConnection <- function(conn, ...) {
  was_valid <- dbIsValid(conn)

  # Clean up even if the connection is invalid: the server may have ended
  # its session while the client still holds a handle.
  # The warning comes last, because `options(warn = 2)` turns it into an error,
  # and nothing after it would run.
  glue_disconnect(conn)

  if (!was_valid) {
    warning("Connection already closed.", call. = FALSE)
  }

  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbDisconnect", "KazamConnection", dbDisconnect_KazamConnection)
