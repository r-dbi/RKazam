#' @rdname DBI
#' @inheritParams DBI::dbDisconnect
#' @usage NULL
dbDisconnect_KazamConnection <- function(conn, ...) {
  if (!dbIsValid(conn)) {
    warning("Connection already closed.", call. = FALSE)
    return(invisible(TRUE))
  }

  DBI::dbDisconnect(conn@state$store)
  conn@state$store <- NULL
  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbDisconnect", "KazamConnection", dbDisconnect_KazamConnection)
