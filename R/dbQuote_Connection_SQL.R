# SQL objects are already quoted.
# These methods only resolve an ambiguity:
# without them, both the `character` methods of this package
# and the `SQL` methods of DBI match a call with an SQL object,
# and the methods package emits a note about the choice.

#' @rdname DBI
#' @usage NULL
dbQuoteIdentifier_KazamConnection_SQL <- function(conn, x, ...) {
  # Optional
  getMethod("dbQuoteIdentifier", c("DBIConnection", "SQL"), asNamespace("DBI"))(conn, x, ...)
}
#' @rdname DBI
#' @export
setMethod("dbQuoteIdentifier", c("KazamConnection", "SQL"), dbQuoteIdentifier_KazamConnection_SQL)

#' @rdname DBI
#' @usage NULL
dbQuoteString_KazamConnection_SQL <- function(conn, x, ...) {
  # Optional
  getMethod("dbQuoteString", c("DBIConnection", "SQL"), asNamespace("DBI"))(conn, x, ...)
}
#' @rdname DBI
#' @export
setMethod("dbQuoteString", c("KazamConnection", "SQL"), dbQuoteString_KazamConnection_SQL)
