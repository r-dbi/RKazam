# The duckdb client.
#
# This file offers the same API as the Kazam client in R/kazam-client.R,
# with the same verbs, arguments, and return values,
# but works by wrapping the duckdb package instead of talking to the Kazam server.
# The glue in R/glue.R calls these functions for connections opened with
# `dbConnect(Kazam(), engine = "duckdb")`, see glue_call().
# duckdb plays the part of the native library that a real back end wraps:
# its DBI methods are used here as that library's C API would be.
# All functions are prefixed with duckdb_client_.
# The verbs are converted one DBI method at a time:
# glue functions that still call the Kazam client skip for duckdb connections.

# Connections ------------------------------------------------------------------

# The named databases that this R process has opened, keyed by name.
# Like the Kazam server's registry, a named database lives in memory
# for the lifetime of the process and is shared by all connections to it.
# duckdb shuts an in-memory database down when its last connection closes,
# so the registry keeps one connection of its own open to each named database.
duckdb_client_databases <- new.env(parent = emptyenv())

# Like kazam_client_connect(), connecting returns a handle that later calls
# pass back to the client: an environment, so that closing it later
# is seen by everyone who holds it.
# ":memory:" gives a private database, a fresh in-memory duckdb instance
# that is gone when the connection closes;
# any other name connects to the shared database of that name.
duckdb_client_connect <- function(dbname) {
  private <- identical(dbname, ":memory:")
  if (private) {
    driver <- duckdb_client_driver()
  } else {
    database <- get0(dbname, envir = duckdb_client_databases, inherits = FALSE)
    if (is.null(database)) {
      driver <- duckdb_client_driver()
      database <- list(driver = driver, keeper = DBI::dbConnect(driver))
      assign(dbname, database, envir = duckdb_client_databases)
    }
    driver <- database$driver
  }

  con <- new.env(parent = emptyenv())
  con$dbname <- dbname
  con$private <- private
  con$connection <- DBI::dbConnect(driver)
  class(con) <- "duckdb_client_connection"
  con
}

# Closes the connections that keep the named databases alive,
# which shuts their duckdb instances down.
# Called when the package is unloaded, so that no instance outlives the code
# that knows about it.
duckdb_client_close_databases <- function() {
  # all.names: a database may be named like a hidden file, e.g. ".cache".
  for (name in ls(duckdb_client_databases, all.names = TRUE)) {
    keeper <- get(name, envir = duckdb_client_databases)$keeper
    # Unloading must not fail, so a database that cannot be shut down
    # (e.g. because duckdb itself is already unloaded) is only forgotten.
    tryCatch(
      if (DBI::dbIsValid(keeper)) {
        DBI::dbDisconnect(keeper, shutdown = TRUE)
      },
      error = function(e) NULL
    )
    rm(list = name, envir = duckdb_client_databases)
  }
}

.onUnload <- function(libpath) {
  duckdb_client_close_databases()
}

# A new in-memory duckdb instance.
# `shared_home = FALSE` keeps duckdb from storing extensions and secrets
# in the user's home directory, which a test run must not touch.
duckdb_client_driver <- function() {
  duckdb::duckdb(shared_home = FALSE)
}

# Like kazam_client_is_open(), tells whether a connection handle can be used.
# duckdb knows whether its connection is still alive: it is not after closing,
# nor in a handle that is saved to a file and restored,
# whose pointer to the native connection is lost on the way.
duckdb_client_is_open <- function(con) {
  !is.null(con$connection) && DBI::dbIsValid(con$connection)
}

# Like kazam_client_disconnect(), closes the connection.
# A private database is shut down with it: recent versions of duckdb
# do that by themselves with the last connection, older ones need to be asked.
# A named database stays open, see duckdb_client_databases.
# A handle that is not open, such as a restored copy, has nothing to close.
duckdb_client_disconnect <- function(con) {
  if (duckdb_client_is_open(con)) {
    DBI::dbDisconnect(con$connection, shutdown = con$private)
  }
  con$connection <- NULL
  invisible(con)
}

# Like kazam_client_server_version(), reports the version of the database
# that a connection talks to: the version of the duckdb library.
duckdb_client_server_version <- function(con) {
  DBI::dbGetInfo(con$connection)$db.version
}

# Like kazam_client_dbname(), reports the name of the database
# that a connection was opened for, as remembered by the handle.
duckdb_client_dbname <- function(con) {
  con$dbname
}

# Types ------------------------------------------------------------------------

# What the duckdb client remembers for the whole process.
duckdb_client_cache <- new.env(parent = emptyenv())

# Like kazam_client_types(), the names of the SQL data types
# that the database understands, from duckdb's catalog of types.
# Asking needs no connection, as for the Kazam client:
# a private instance answers, once per process, because
# the types are those of the duckdb library and do not change.
# duckdb lists the names in lower case, the Kazam client in upper case.
duckdb_client_types <- function() {
  if (is.null(duckdb_client_cache$types)) {
    con <- DBI::dbConnect(duckdb_client_driver())
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    sql <- "SELECT DISTINCT type_name FROM duckdb_types() ORDER BY type_name"
    duckdb_client_cache$types <- toupper(DBI::dbGetQuery(con, sql)$type_name)
  }
  duckdb_client_cache$types
}
