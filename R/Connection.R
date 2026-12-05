#' @include Driver.R
NULL

KazamConnection <- function(dbname, state) {
  new("KazamConnection", dbname = dbname, state = state)
}

#' @rdname DBI
#' @export
setClass(
  "KazamConnection",
  contains = "DBIConnection",
  slots = list(
    dbname = "character",
    # Mutable state lives in an environment, created and filled by the glue:
    # S4 objects are copied on modification,
    # but all copies of a connection must see that it has been closed.
    state = "environment"
  )
)

# Without an `initialize()` method, all objects created with `new()`
# would share the environment of the class prototype.
setMethod("initialize", "KazamConnection", function(.Object, ...) {
  glue_fresh_state(callNextMethod(.Object, ...))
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
