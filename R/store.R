# The store: DuckDB databases that execute the SQL.
#
# DuckDB opens a database file only once per process.
# All connections to the same file must share one database instance,
# otherwise a second connection can't open the file,
# and a table written by one connection isn't visible from another one.
# duckdb 2.x has its own cache of database instances,
# but it refuses to reuse an instance with `shared_home = FALSE`,
# which keeps DuckDB's extensions and secrets out of the home directory.
# This registry therefore keeps one instance per file,
# together with the number of connections that use it.
# In-memory databases are never shared: each connection gets its own.
kazam_databases <- new.env(parent = emptyenv())

# The registry key for a database file: an absolute path, `NA` for an in-memory database.
kazam_store_key <- function(dbname) {
  # An empty name means an in-memory database, as in duckdb
  if (dbname %in% c("", ":memory:")) {
    return(NA_character_)
  }
  # Follows symbolic links, also dangling ones, for which file.exists() is FALSE.
  # Sys.readlink() gives "" for a file that is no link, and NA for one that does not exist.
  # The limit guards against cycles.
  for (i in seq_len(20)) {
    target <- Sys.readlink(dbname)
    if (is.na(target) || !nzchar(target)) {
      break
    }
    dbname <- if (startsWith(target, "/")) target else file.path(dirname(dbname), target)
  }
  if (file.exists(dbname)) {
    # Resolves symbolic links, so that a link and its target share one database
    normalizePath(dbname)
  } else {
    # normalizePath() returns a relative path for a file that doesn't exist yet,
    # so the directory, which must exist, is normalized instead
    file.path(normalizePath(dirname(dbname), mustWork = FALSE), basename(dbname))
  }
}

# Opens a connection to the store, returns it with its registry key
kazam_store_open <- function(dbname) {
  key <- kazam_store_key(dbname)
  if (is.na(key)) {
    drv <- duckdb::duckdb(shared_home = FALSE)
  } else {
    entry <- kazam_databases[[key]]
    if (is.null(entry)) {
      entry <- list(drv = duckdb::duckdb(key, shared_home = FALSE), n = 0L)
    }
    entry$n <- entry$n + 1L
    kazam_databases[[key]] <- entry
    drv <- entry$drv
  }

  # 64-bit integers are always fetched as `integer64`, which needs bit64,
  # the connection converts them as requested by its `bigint` argument.
  list(store = DBI::dbConnect(drv, bigint = "integer64"), key = key)
}

# Closes a connection to the store, and the database when no connection uses it.
# The key is the one computed when opening:
# computing it again would give a different result after setwd().
kazam_store_close <- function(key, store) {
  if (is.na(key)) {
    DBI::dbDisconnect(store, shutdown = TRUE)
    return(invisible())
  }

  DBI::dbDisconnect(store, shutdown = FALSE)
  entry <- kazam_databases[[key]]
  if (is.null(entry)) {
    # Not registered, nothing else to close
    return(invisible())
  }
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
