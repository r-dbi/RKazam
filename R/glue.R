#' @include RKazam-package.R
NULL

# Glue between the DBI methods and the database client.
#
# The DBI methods in R/db*_*.R validate their arguments and call the
# glue_*() functions defined here.
# The glue owns the state of DBI objects and converts between the conventions
# of R and DBI and those of the client in R/kazam-client.R.
# The DBI methods never call the client or the server directly.

# Driver ----------------------------------------------------------------------

# A driver object holds no resources: there is nothing to open or to close
# before connecting, so a driver is always valid.
# A back end that loads a shared library or starts a service would check here
# that it is still available.
glue_driver_is_valid <- function(drv) {
  TRUE
}

# DBI asks for the version of the back-end package and of the client library.
# The package version comes from R, the client reports its own version,
# and both are returned as package_version objects so that they can be compared.
glue_driver_info <- function(drv) {
  list(
    driver.version = utils::packageVersion(utils::packageName()),
    client.version = package_version(kazam_client_version())
  )
}

# State -----------------------------------------------------------------------

# A DBI object keeps everything that changes over its lifetime,
# such as the client handle, in an environment in its `state` slot.
# Environments are not copied when an S4 object is modified,
# so every copy of a connection sees the same state.
glue_new_state <- function() {
  new.env(parent = emptyenv())
}

# Called from the initialize() methods of the classes with a `state` slot.
# Without it, all objects created with a bare `new()` would share one environment,
# the default value of the slot in the class prototype.
# Only that environment is replaced:
# an object that is initialized again, or copied with `new(class, object)`,
# keeps its state, and so stays linked to the original.
glue_fresh_state <- function(object) {
  prototype <- methods::getClass(class(object))@prototype
  if (identical(object@state, attr(prototype, "state"))) {
    object@state <- glue_new_state()
  }
  object
}

# Connection ------------------------------------------------------------------

# Opens a client connection to the database and keeps its handle
# in a new state environment for the KazamConnection object.
glue_connect <- function(dbname) {
  state <- glue_new_state()
  state$client <- kazam_client_connect(dbname)
  state
}

# A connection is valid while its client handle is open.
# A connection object created with a bare `new()` has no client handle at all.
glue_connection_is_valid <- function(conn) {
  client <- conn@state$client
  !is.null(client) && kazam_client_is_open(client)
}

# Closes the client connection and forgets the handle,
# so that the connection object is no longer valid
# and holds no reference to resources that are gone.
glue_disconnect <- function(conn) {
  client <- conn@state$client
  if (!is.null(client)) {
    kazam_client_disconnect(client)
    conn@state$client <- NULL
  }
  invisible(conn)
}

# DBI asks for the version of the server and for the coordinates of the connection.
# The client asks the server for its version and knows what it connected to.
# Kazam runs inside the R process, without users or a network,
# so the components that do not apply are NA, as the DBI specification asks.
# A password is never part of the result.
glue_connection_info <- function(conn) {
  client <- conn@state$client
  if (is.null(client)) {
    stop("The connection is closed.", call. = FALSE)
  }
  list(
    db.version = kazam_client_server_version(client),
    dbname = kazam_client_dbname(client),
    username = NA_character_,
    host = NA_character_,
    port = NA_character_
  )
}

# Data types ------------------------------------------------------------------

# Maps an R object to the name of a Kazam SQL type.
# The server defines the vocabulary of type names (see kazam_server_types),
# the glue decides which R classes map onto which of these names.
# This is the whole mapping:
#
# | R class                              | Kazam SQL type |
# |--------------------------------------|----------------|
# | logical                              | BOOLEAN        |
# | integer                              | INTEGER        |
# | integer64 (bit64)                    | BIGINT         |
# | numeric                              | DOUBLE         |
# | character, factor, ordered           | VARCHAR        |
# | blob, list of raw vectors            | BLOB           |
# | Date                                 | DATE           |
# | difftime, hms                        | TIME           |
# | POSIXct, POSIXlt                     | TIMESTAMP      |
#
# Classes are checked before the base types they are built on:
# a Date is a double, and a factor is an integer.
# For a data frame, the result has one type per column.
glue_data_type <- function(obj) {
  if (is.data.frame(obj)) {
    return(vapply(obj, glue_data_type, character(1)))
  }

  # I() only marks an object to be used as is, it does not change its type.
  if (inherits(obj, "AsIs")) {
    class(obj) <- setdiff(class(obj), "AsIs")
  }

  type <- if (is.factor(obj)) {
    "VARCHAR"
  } else if (inherits(obj, "blob")) {
    "BLOB"
  } else if (inherits(obj, "integer64")) {
    "BIGINT"
  } else if (inherits(obj, "Date")) {
    "DATE"
  } else if (inherits(obj, "difftime")) {
    "TIME"
  } else if (inherits(obj, c("POSIXct", "POSIXlt"))) {
    "TIMESTAMP"
  } else if (
    is.list(obj) &&
      all(vapply(obj, function(x) is.null(x) || is.raw(x), logical(1)))
  ) {
    "BLOB"
  } else if (is.logical(obj)) {
    "BOOLEAN"
  } else if (is.integer(obj)) {
    "INTEGER"
  } else if (is.numeric(obj)) {
    "DOUBLE"
  } else if (is.character(obj)) {
    "VARCHAR"
  } else {
    stop(
      "Can't map an object of class ",
      paste(class(obj), collapse = "/"),
      " to a Kazam SQL type.",
      call. = FALSE
    )
  }

  # Guard against the mapping drifting away from the server's vocabulary.
  stopifnot(type %in% kazam_client_types())
  type
}
