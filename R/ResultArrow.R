#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement, state = glue_new_state()) {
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
    # The same state as for KazamResult, created and filled by the glue:
    # an Arrow result runs the same client statement, only fetching differs.
    state = "environment"
  )
)

# Without an `initialize()` method, all objects created with `new()`
# would share the environment of the class prototype.
setMethod("initialize", "KazamResultArrow", function(.Object, ...) {
  glue_fresh_state(callNextMethod(.Object, ...))
})
