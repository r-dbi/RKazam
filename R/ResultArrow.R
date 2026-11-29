#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement) {
  # TODO: Initialize result
  # Mutable state lives in an environment:
  # all copies of a result must see that it has been cleared.
  # Objects created otherwise get their own environment from `initialize()`.
  state <- new.env(parent = emptyenv())

  new("KazamResultArrow",
    connection = connection,
    statement = statement,
    state = state
  )
}

#' @rdname DBI
#' @export
setClass(
  "KazamResultArrow",
  contains = "DBIResultArrow",
  slots = list(
    connection = "KazamConnection",
    statement = "character",
    state = "environment"
  )
)

# Gives every new object its own state, also with a bare `new("KazamResultArrow")`,
# and keeps the state of an object that is initialized again
setMethod("initialize", "KazamResultArrow", function(.Object, ...) {
  kazam_fresh_state(callNextMethod(.Object, ...))
})
