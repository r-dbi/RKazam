# Helpers for the table methods.

# Validates a table name and splits it into schema and table.
# A name can be a string or an `SQL` object with a quoted, possibly qualified name.
kazam_table_name <- function(conn, name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be a single string.", call. = FALSE)
  }
  id <- dbUnquoteIdentifier(conn, dbQuoteIdentifier(conn, name))[[1]]
  parts <- unname(id@name)
  list(
    schema = if (length(parts) > 1L) parts[[length(parts) - 1L]] else NA_character_,
    table = parts[[length(parts)]]
  )
}

# Lists tables and views, including temporary ones, from the catalog of the store
kazam_list_tables <- function(conn, table = NULL, schema = NA_character_) {
  store <- kazam_store(conn)
  sql <- "SELECT DISTINCT table_name FROM information_schema.tables WHERE TRUE"
  params <- list()
  if (!is.null(table)) {
    # Case-sensitive, unlike unquoted identifiers in DuckDB:
    # a table created as "Tbl" is not found as "tbl"
    sql <- paste0(sql, " AND table_name = ?")
    params <- c(params, table)
  }
  if (!is.na(schema)) {
    sql <- paste0(sql, " AND table_schema = ?")
    params <- c(params, schema)
  } else {
    # Unqualified names refer to the default schema
    sql <- paste0(sql, " AND table_schema = current_schema()")
  }
  sql <- paste0(sql, " ORDER BY table_name")

  if (length(params) == 0L) {
    DBI::dbGetQuery(store, sql)[[1]]
  } else {
    DBI::dbGetQuery(store, sql, params = params)[[1]]
  }
}
