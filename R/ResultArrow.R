#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement, inner) {
  # Same layout as for KazamResult,
  # so that the helpers kazam_inner() and kazam_clear() work for both.
  # Objects created otherwise get their own environment from `initialize()`.
  state <- new.env(parent = emptyenv())
  # The Arrow result set of the store, `NULL` after clearing
  state$inner <- inner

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
