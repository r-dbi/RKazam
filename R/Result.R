#' @include Connection.R
NULL

KazamResult <- function(connection, statement) {
  # TODO: Initialize result
  # Mutable state lives in an environment:
  # all copies of a result must see that it has been cleared.
  # Each new result gets its own environment.
  state <- new.env(parent = emptyenv())

  new("KazamResult",
    connection = connection,
    statement = statement,
    state = state
  )
}

#' @rdname DBI
#' @export
setClass(
  "KazamResult",
  contains = "DBIResult",
  slots = list(
    connection = "KazamConnection",
    statement = "character",
    state = "environment"
  )
)
