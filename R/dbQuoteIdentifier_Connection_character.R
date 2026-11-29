#' @rdname DBI
#' @inheritParams DBI::dbQuoteIdentifier
#' @usage NULL
dbQuoteIdentifier_KazamConnection_character <- function(conn, x, ...) {
  # Already quoted
  if (is(x, "SQL")) {
    return(x)
  }
  if (anyNA(x)) {
    stop("Can't quote missing identifiers.", call. = FALSE)
  }

  # SQL-92 style: double quotes, with embedded double quotes doubled.
  # The validity of the identifier is checked by the database, not here.
  # sprintf() keeps zero-length input zero-length, unlike paste0()
  quoted <- sprintf('"%s"', gsub('"', '""', x, fixed = TRUE))
  SQL(quoted, names = names(x))
}
#' @rdname DBI
#' @export
setMethod("dbQuoteIdentifier", c("KazamConnection", "character"), dbQuoteIdentifier_KazamConnection_character)
