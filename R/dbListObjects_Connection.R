#' @rdname DBI
#' @section dbListObjects():
#' The connection exposes no schemas, so every object is a table
#' and none is a prefix; for both engines, a prefix gives an empty result,
#' e.g. `dbListObjects(con, prefix = Id(schema = "s"))` returns 0 rows
#' even if a duckdb connection has a table `s.x`.
#' @inheritParams DBI::dbListObjects
#' @usage NULL
dbListObjects_KazamConnection <- function(conn, prefix = NULL, ...) {
  glue_list_objects(conn, prefix)
}
#' @rdname DBI
#' @export
setMethod("dbListObjects", "KazamConnection", dbListObjects_KazamConnection)
