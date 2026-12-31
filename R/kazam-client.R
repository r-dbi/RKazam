# The Kazam client library.
#
# This file plays the part of the client library of a database,
# such as libpq for Postgres or the C API of SQLite.
# Its functions work with handles and verbs and know nothing about DBI:
# the glue in R/glue.R translates between the two worlds.
# All functions are prefixed with kazam_client_.

# Version ----------------------------------------------------------------------

# Like PQlibVersion() in libpq or sqlite3_libversion() in SQLite,
# the client reports its own version as a string,
# without talking to a server.
# The client is versioned independently of the R package that wraps it.
kazam_client_version <- function() {
  "0.0.1"
}

# Wire -------------------------------------------------------------------------

# All traffic to the server goes through this function,
# which stands in for the network connection of a real client library.
# It turns an error reply into an R error.
kazam_client_request <- function(session, request) {
  reply <- kazam_server_request(session, request)
  if (!isTRUE(reply$ok)) {
    stop(reply$message, call. = FALSE)
  }
  reply
}

# Types ------------------------------------------------------------------------

# The names of the SQL data types that the server understands,
# much like the catalog of built-in types in Postgres.
# Asking needs no connection, so a driver can map R types to SQL types
# before connecting.
kazam_client_types <- function() {
  kazam_client_request(NULL, list(op = "types"))$types
}

# Connections ------------------------------------------------------------------

# The connections that this R process has opened, keyed by session id.
# A real client holds a socket or a file handle for each connection,
# which belongs to the process that opened it.
# A handle that is saved to a file and restored, or sent to another process,
# is a copy without that socket: it is not the handle registered here.
kazam_client_sockets <- new.env(parent = emptyenv())

# Like PQconnectdb() in libpq or sqlite3_open() in SQLite,
# connecting returns a handle that later calls pass back to the client.
# The server opens a session for the connection and replies with its id,
# the only thing the client needs to remember to address the session,
# much like a socket in a real client library.
# The handle is an environment so that closing it later
# is seen by everyone who holds it.
kazam_client_connect <- function(dbname) {
  reply <- kazam_client_request(
    NULL,
    list(op = "open_session", dbname = dbname)
  )
  con <- new.env(parent = emptyenv())
  con$dbname <- dbname
  con$session <- reply$session
  class(con) <- "kazam_connection"
  assign(con$session, con, envir = kazam_client_sockets)
  con
}

# Whether this handle is the one the client opened and still holds a socket for.
# The id is checked first: looking up an empty name is an error in R,
# and asking about a handle must never fail.
kazam_client_owns <- function(con) {
  session <- con$session
  if (
    !is.character(session) ||
      length(session) != 1 ||
      is.na(session) ||
      !nzchar(session)
  ) {
    return(FALSE)
  }
  registered <- get0(session, envir = kazam_client_sockets, inherits = FALSE)
  identical(registered, con)
}

# Like PQstatus() in libpq, tells whether a connection handle can be used.
# The client first checks locally that the handle is the one it opened,
# then asks the server whether the session is still alive,
# because the server may have ended it.
kazam_client_is_open <- function(con) {
  if (!kazam_client_owns(con)) {
    return(FALSE)
  }
  kazam_client_request(con$session, list(op = "session_status"))$open
}

# Like PQfinish() in libpq or sqlite3_close() in SQLite,
# disconnecting ends the server session and releases the socket.
# Only the handle that the client opened owns the socket:
# for a copy, such as a handle restored from a file, there is nothing to close.
kazam_client_disconnect <- function(con) {
  if (!kazam_client_owns(con)) {
    return(invisible(con))
  }
  rm(list = con$session, envir = kazam_client_sockets)
  kazam_client_request(con$session, list(op = "close_session"))
  invisible(con)
}

# Like PQserverVersion() in libpq, reports the version of the server
# that a connection talks to, which may differ from the client's own version.
# The client asks the server instead of assuming that both are the same.
kazam_client_server_version <- function(con) {
  kazam_client_request(con$session, list(op = "server_version"))$version
}

# Like PQdb() in libpq, reports the name of the database
# that a connection was opened for.
# The handle remembers it, so no round trip to the server is needed.
kazam_client_dbname <- function(con) {
  con$dbname
}
