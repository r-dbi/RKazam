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
