#' @include Connection.R
NULL

KazamResult <- function(connection, statement, state = glue_new_state()) {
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
    # Mutable state lives in an environment, created and filled by the glue,
    # as for connections: all copies of a result must see that it has been cleared.
    state = "environment"
  )
)

# Without an `initialize()` method, all objects created with `new()`
# would share the environment of the class prototype.
setMethod("initialize", "KazamResult", function(.Object, ...) {
  glue_fresh_state(callNextMethod(.Object, ...))
})
