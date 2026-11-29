#' @rdname DBI
#' @inheritParams DBI::dbDisconnect
#' @usage NULL
dbDisconnect_KazamConnection <- function(conn, ...) {
  if (!dbIsValid(conn)) {
    warning("Connection already closed.", call. = FALSE)
    return(invisible(TRUE))
  }

  # Failure to clear a result set is reported here
  kazam_clear_open_result(conn, "There is an open result set, clearing it.")

  kazam_store_close(conn@dbname, conn@state$store)
  conn@state$store <- NULL
  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbDisconnect", "KazamConnection", dbDisconnect_KazamConnection)
