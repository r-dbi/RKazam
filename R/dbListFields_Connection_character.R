#' @rdname DBI
#' @inheritParams DBI::dbListFields
#' @usage NULL
dbListFields_KazamConnection_character <- function(conn, name, ...) {
  glue_list_fields(conn, name)
}
#' @rdname DBI
#' @export
setMethod("dbListFields", c("KazamConnection", "character"), dbListFields_KazamConnection_character)
