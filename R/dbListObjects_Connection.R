#' @rdname DBI
#' @inheritParams DBI::dbListObjects
#' @usage NULL
dbListObjects_KazamConnection <- function(conn, prefix = NULL, ...) {
  if (is.null(prefix)) {
    # Without a prefix: the tables in the default schema, and all schemas as prefixes
    tables <- lapply(kazam_list_tables(conn), function(x) Id(table = x))
    schemas <- DBI::dbGetQuery(
      kazam_store(conn),
      "SELECT DISTINCT schema_name FROM information_schema.schemata ORDER BY schema_name"
    )[[1]]
    prefixes <- lapply(schemas, function(x) Id(schema = x))
  } else {
    if (!is(prefix, "Id") || length(prefix@name) != 1L) {
      stop("`prefix` must be an `Id` object that names a schema.", call. = FALSE)
    }
    # With a schema as prefix: the tables in that schema
    schema <- unname(prefix@name)
    tables <- lapply(
      kazam_list_tables(conn, schema = schema),
      function(x) Id(schema = schema, table = x)
    )
    prefixes <- list()
  }

  data.frame(
    table = I(c(tables, prefixes)),
    is_prefix = rep(c(FALSE, TRUE), c(length(tables), length(prefixes)))
  )
}
#' @rdname DBI
#' @export
setMethod("dbListObjects", "KazamConnection", dbListObjects_KazamConnection)
