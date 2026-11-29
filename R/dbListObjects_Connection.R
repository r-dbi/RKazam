#' @rdname DBI
#' @inheritParams DBI::dbListObjects
#' @usage NULL
dbListObjects_KazamConnection <- function(conn, prefix = NULL, ...) {
  # TODO: Implement as needed, or remove (default DBI implementation exists)
  testthat::skip("Not yet implemented: dbListObjects(Connection)")
}
#' @rdname DBI
#' @export
setMethod("dbListObjects", "KazamConnection", dbListObjects_KazamConnection)
