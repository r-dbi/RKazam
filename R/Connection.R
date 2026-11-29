#' @include Driver.R
NULL

KazamConnection <- function() {
  # TODO: Add arguments
  new("KazamConnection")
}

#' @rdname DBI
#' @export
setClass(
  "KazamConnection",
  contains = "DBIConnection",
  slots = list(
    dbname = "character",
    bigint = "character",
    # TODO: Keep mutable state (for example the open result set) in this environment:
    # S4 objects are copied on modification,
    # but all copies of a connection must see that it has been closed.
    state = "environment"
  )
)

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
