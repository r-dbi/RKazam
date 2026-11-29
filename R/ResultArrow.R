#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement) {
  # TODO: Initialize result
  # Mutable state lives in an environment:
  # all copies of a result must see that it has been cleared.
  # Each new result gets its own environment.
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

# Gives every new object its own state, also with a bare `new("KazamResultArrow")`:
# without this method, all such objects would share the prototype's environment
setMethod("initialize", "KazamResultArrow", function(.Object, ..., state = new.env(parent = emptyenv())) {
  callNextMethod(.Object, ..., state = state)
})
