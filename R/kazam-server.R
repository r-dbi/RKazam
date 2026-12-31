# The Kazam server.
#
# This file plays the part of the database server.
# The client in R/kazam-client.R talks to it only through
# kazam_server_request(), which takes a request and returns a reply,
# both plain lists, just like a network protocol.
# The server knows nothing about DBI or about the client's internals.
# All functions are prefixed with kazam_server_.

# Version ----------------------------------------------------------------------

# The version of the server, reported to clients on request.
# It is versioned independently of the client and of the R package.
kazam_server_version <- "0.0.1"

# Types ------------------------------------------------------------------------

# The data types of the Kazam SQL dialect, the one place that defines them.
# The parser will accept exactly these names in CREATE TABLE and CAST,
# and tables will store each column as the R vector given here.
# The names are also understood by duckdb, so that the same SQL works there.
kazam_server_types <- list(
  BOOLEAN = logical(),
  INTEGER = integer(),
  # 64-bit integers are stored as doubles, exact up to 2^53,
  # because base R has no 64-bit integer type.
  BIGINT = double(),
  DOUBLE = double(),
  VARCHAR = character(),
  # Each value is a raw vector, or NULL for a missing value.
  BLOB = list(),
  DATE = structure(double(), class = "Date"),
  # The time of day in seconds since midnight.
  TIME = structure(double(), class = "difftime", units = "secs"),
  TIMESTAMP = structure(double(), class = c("POSIXct", "POSIXt"), tzone = "UTC")
)

# Databases --------------------------------------------------------------------

# The registry of databases, keyed by name.
# Like files on disk, a database outlives the connections to it,
# and all connections that open the same name share the same database.
# The special name ":memory:" gives each connection a private database
# that is not registered, as in SQLite and duckdb.
# A named database stays in the registry after its last session has closed,
# for as long as the R process runs, just as a file stays on disk:
# a later connection to the same name finds the tables it left.
# A private ":memory:" database is held only by its session,
# so it goes away when the session is closed.
kazam_server_databases <- new.env(parent = emptyenv())

# A database is an environment that will hold its tables,
# so that changes made through one session are seen by the others.
kazam_server_new_database <- function() {
  database <- new.env(parent = emptyenv())
  database$tables <- new.env(parent = emptyenv())
  database
}

kazam_server_database <- function(dbname) {
  if (dbname == ":memory:") {
    return(kazam_server_new_database())
  }
  if (!exists(dbname, envir = kazam_server_databases, inherits = FALSE)) {
    assign(dbname, kazam_server_new_database(), envir = kazam_server_databases)
  }
  get(dbname, envir = kazam_server_databases, inherits = FALSE)
}

# Sessions ---------------------------------------------------------------------

# A session is the server side of a connection.
# It points to its database and will hold what belongs to the connection only,
# such as temporary tables and the state of a transaction.
# Clients address a session by its id, a string handed out on opening.
kazam_server_sessions <- new.env(parent = emptyenv())
kazam_server_counter <- new.env(parent = emptyenv())
kazam_server_counter$last <- 0

kazam_server_open_session <- function(dbname) {
  # The server checks its input itself instead of trusting the client,
  # and answers a bad request with an error reply rather than failing.
  if (!is.character(dbname) || length(dbname) != 1 || is.na(dbname)) {
    return(list(
      ok = FALSE,
      message = "The database name must be a single string."
    ))
  }

  kazam_server_counter$last <- kazam_server_counter$last + 1
  id <- paste0("session-", kazam_server_counter$last)

  session <- new.env(parent = emptyenv())
  session$id <- id
  session$dbname <- dbname
  session$database <- kazam_server_database(dbname)
  session$temp_tables <- new.env(parent = emptyenv())
  assign(id, session, envir = kazam_server_sessions)

  list(ok = TRUE, session = id)
}

# Whether a session with this id is open, like a ping in a real protocol.
# A session that the server never opened, or has closed, is not open.
# The reply is not an error either way: asking is always allowed.
kazam_server_session_status <- function(session) {
  # An empty id is checked first, because exists("") is an error in R.
  open <- is.character(session) &&
    length(session) == 1 &&
    !is.na(session) &&
    nzchar(session) &&
    exists(session, envir = kazam_server_sessions, inherits = FALSE)
  list(ok = TRUE, open = open)
}

# Ends a session, the server side of disconnecting.
# Removing the session from the registry is all it takes:
# its temporary tables, and a private ":memory:" database,
# are referenced only by the session and are freed with it.
# Closing a session that is not open is not an error,
# so that a client can always clean up.
kazam_server_close_session <- function(session) {
  if (kazam_server_session_status(session)$open) {
    rm(list = session, envir = kazam_server_sessions)
  }
  list(ok = TRUE)
}

# Wire protocol ----------------------------------------------------------------

# The single entry point of the server.
# `session` is the id of the session that sends the request;
# requests that do not depend on a session,
# such as "types", "server_version", and "open_session",
# accept NULL.
# Every reply carries `ok`, and an error reply also carries `message`,
# so that the client decides how to report errors.
kazam_server_request <- function(session, request) {
  switch(
    request$op,
    types = list(ok = TRUE, types = names(kazam_server_types)),
    server_version = list(ok = TRUE, version = kazam_server_version),
    open_session = kazam_server_open_session(request$dbname),
    session_status = kazam_server_session_status(session),
    close_session = kazam_server_close_session(session),
    list(ok = FALSE, message = paste0("Unknown request: ", request$op))
  )
}
