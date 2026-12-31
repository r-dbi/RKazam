#' @rdname DBI
#' @usage NULL
dbQuoteIdentifier_KazamConnection_Id <- function(conn, x, ...) {
  # All methods that take a table as an Id quote it first, which drops the names
  # of the components: without this check, dbRemoveTable(con, Id(schema = "s"))
  # would remove the table "s".
  # A back end with schemas accepts them here, and checks for a table elsewhere.
  components <- names(x@name)
  if (
    !is.null(components) &&
      !("table" %in% components && all(components %in% c("table", "column")))
  ) {
    stop(
      "An `Id` must have a `table` component, and Kazam does not support schemas.",
      call. = FALSE
    )
  }

  getMethod("dbQuoteIdentifier", c("DBIConnection", "Id"), asNamespace("DBI"))(conn, x, ...)
}
#' @rdname DBI
#' @export
setMethod("dbQuoteIdentifier", c("KazamConnection", "Id"), dbQuoteIdentifier_KazamConnection_Id)
