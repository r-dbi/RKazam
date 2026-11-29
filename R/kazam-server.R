# The Kazam server.
#
# This file plays the part of the database server.
# The client in R/kazam-client.R talks to it only through
# kazam_server_request(), which takes a request and returns a reply,
# both plain lists, just like a network protocol.
# The server knows nothing about DBI or about the client's internals.
# All functions are prefixed with kazam_server_.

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

# Wire protocol ----------------------------------------------------------------

# The single entry point of the server.
# `session` identifies the connection that sends the request;
# requests that do not depend on a connection, such as "types", accept NULL.
# Every reply carries `ok`, and an error reply also carries `message`,
# so that the client decides how to report errors.
kazam_server_request <- function(session, request) {
  switch(
    request$op,
    types = list(ok = TRUE, types = names(kazam_server_types)),
    list(ok = FALSE, message = paste0("Unknown request: ", request$op))
  )
}
