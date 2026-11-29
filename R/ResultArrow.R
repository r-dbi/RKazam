#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement, inner) {
  # Same layout as for KazamResult,
  # so that the helpers kazam_inner() and kazam_clear() work for both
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

# Gives every new object its own state, also with a bare `new("KazamResultArrow")`:
# without this method, all such objects would share the prototype's environment
setMethod("initialize", "KazamResultArrow", function(.Object, ..., state = new.env(parent = emptyenv())) {
  callNextMethod(.Object, ..., state = state)
})
