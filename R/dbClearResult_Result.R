#' @rdname DBI
#' @inheritParams DBI::dbClearResult
#' @usage NULL
dbClearResult_KazamResult <- function(res, ...) {
  if (!dbIsValid(res)) {
    warning("Result already cleared.", call. = FALSE)
    return(invisible(TRUE))
  }

  DBI::dbClearResult(res@state$inner)
  res@state$inner <- NULL
  conn_state <- res@connection@state
  if (identical(conn_state$result, res)) {
    conn_state$result <- NULL
  }
  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbClearResult", "KazamResult", dbClearResult_KazamResult)
