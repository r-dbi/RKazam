#' @rdname DBI
#' @inheritParams DBI::dbQuoteString
#' @usage NULL
dbQuoteString_KazamConnection_character <- function(conn, x, ...) {
  # Already quoted
  if (is(x, "SQL")) {
    return(x)
  }

  # Single quotes, with embedded single quotes doubled.
  # Missing values become an unquoted NULL.
  # sprintf() keeps zero-length input zero-length, unlike paste0()
  quoted <- sprintf("'%s'", gsub("'", "''", x, fixed = TRUE))
  quoted[is.na(x)] <- "NULL"
  SQL(quoted, names = names(x))
}
#' @rdname DBI
#' @export
setMethod("dbQuoteString", c("KazamConnection", "character"), dbQuoteString_KazamConnection_character)
