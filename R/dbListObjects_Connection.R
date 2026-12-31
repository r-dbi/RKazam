#' @rdname DBI
#' @section dbListObjects():
#' Kazam has no schemas, so every object is a table and none is a prefix,
#' and a `prefix` gives an empty result.
#' @inheritParams DBI::dbListObjects
#' @usage NULL
dbListObjects_KazamConnection <- function(conn, prefix = NULL, ...) {
  glue_list_objects(conn, prefix)
}
#' @rdname DBI
#' @export
setMethod("dbListObjects", "KazamConnection", dbListObjects_KazamConnection)
