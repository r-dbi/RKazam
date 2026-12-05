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
