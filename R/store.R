# The store: DuckDB databases that execute the SQL.
#
# DuckDB opens a database file only once per process.
# All connections to the same file must share one database instance,
# otherwise a second connection can't open the file,
# and a table written by one connection isn't visible from another one.
# This registry keeps one instance per file,
# together with the number of connections that use it.
# In-memory databases are never shared: each connection gets its own.
kazam_databases <- new.env(parent = emptyenv())

kazam_store_open <- function(dbname) {
  if (dbname == ":memory:") {
    drv <- duckdb::duckdb(shared_home = FALSE)
  } else {
    key <- normalizePath(dbname, mustWork = FALSE)
    entry <- kazam_databases[[key]]
    if (is.null(entry)) {
      entry <- list(drv = duckdb::duckdb(dbname, shared_home = FALSE), n = 0L)
    }
    entry$n <- entry$n + 1L
    kazam_databases[[key]] <- entry
    drv <- entry$drv
  }

  # 64-bit integers are always fetched as `integer64`, which needs bit64,
  # the connection converts them as requested by its `bigint` argument.
  DBI::dbConnect(drv, bigint = "integer64")
}

kazam_store_close <- function(dbname, store) {
  if (dbname == ":memory:") {
    DBI::dbDisconnect(store, shutdown = TRUE)
    return(invisible())
  }

  DBI::dbDisconnect(store, shutdown = FALSE)
  key <- normalizePath(dbname, mustWork = FALSE)
  entry <- kazam_databases[[key]]
  entry$n <- entry$n - 1L
  if (entry$n == 0L) {
    # The last connection closes the database file
    duckdb::duckdb_shutdown(entry$drv)
    rm(list = key, envir = kazam_databases)
  } else {
    kazam_databases[[key]] <- entry
  }
  invisible()
}
