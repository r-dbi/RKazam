#' @rdname DBI
#' @inheritParams DBI::dbListFields
#' @usage NULL
dbListFields_KazamConnection_Id <- function(conn, name, ...) {
  # DBI's method for Id runs a query with `WHERE 0 = 1`,
  # which the Kazam server does not support; the catalog has the answer.
  glue_list_fields(conn, name)
}
#' @rdname DBI
#' @export
setMethod("dbListFields", c("KazamConnection", "Id"), dbListFields_KazamConnection_Id)
