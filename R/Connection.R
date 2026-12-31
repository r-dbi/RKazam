#' @include Driver.R
NULL

KazamConnection <- function() {
  # TODO: Add arguments
  # Mutable state lives in an environment:
  # S4 objects are copied on modification,
  # but all copies of a connection must see that it has been closed.
  # Objects created otherwise get their own environment from `initialize()`.
  state <- new.env(parent = emptyenv())

  new("KazamConnection", state = state)
}

#' @rdname DBI
#' @export
setClass(
  "KazamConnection",
  contains = "DBIConnection",
  slots = list(
    dbname = "character",
    bigint = "character",
    state = "environment"
  )
)

# Without an `initialize()` method, all objects created with `new()`
# would share the environment of the class prototype.
# Replaces only that environment:
# an object that is initialized again, or copied with `new(class, object)`,
# keeps its state, and so stays linked to the original.
# Shared by KazamConnection, KazamResult, and KazamResultArrow.
kazam_fresh_state <- function(object) {
  prototype <- methods::getClass(class(object))@prototype
  if (identical(object@state, attr(prototype, "state"))) {
    object@state <- new.env(parent = emptyenv())
  }
  object
}

# Gives every new object its own state, also with a bare `new("KazamConnection")`,
# and keeps the state of an object that is initialized again
setMethod("initialize", "KazamConnection", function(.Object, ...) {
  kazam_fresh_state(callNextMethod(.Object, ...))
})

#' @export
DBI::dbIsReadOnly

#' @export
DBI::dbQuoteLiteral

#' @export
DBI::dbUnquoteIdentifier

#' @export
DBI::dbGetQuery

#' @export
DBI::dbGetQueryArrow

#' @export
DBI::dbFetch

#' @export
DBI::dbFetchArrowChunk

#' @export
DBI::dbExecute

#' @export
DBI::dbReadTable

#' @export
DBI::dbReadTableArrow

#' @export
DBI::dbWriteTable

#' @export
DBI::dbWriteTableArrow

#' @export
DBI::dbCreateTable

#' @export
DBI::dbCreateTableArrow

#' @export
DBI::dbAppendTable

#' @export
DBI::dbAppendTableArrow

#' @export
DBI::dbBind

#' @export
DBI::dbBindArrow

#' @export
DBI::dbListObjects

#' @export
DBI::dbWithTransaction
