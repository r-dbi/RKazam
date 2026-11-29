#' @rdname DBI
#' @inheritParams DBI::dbIsValid
#' @usage NULL
dbIsValid_KazamConnection <- function(dbObj, ...) {
  store <- dbObj@state$store
  # The store is `NULL` after `dbDisconnect()`.
  # A serialized and restored connection still has a store object,
  # but its handle to the database is no longer valid.
  !is.null(store) && DBI::dbIsValid(store)
}
#' @rdname DBI
#' @export
setMethod("dbIsValid", "KazamConnection", dbIsValid_KazamConnection)
