#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamResultArrow <- function(dbObj, ...) {
  # The default method in DBI expects a `result` slot,
  # which only DBI's own Arrow results have
  list(
    statement = dbGetStatement(dbObj),
    row.count = dbGetRowCount(dbObj),
    rows.affected = dbGetRowsAffected(dbObj),
    has.completed = dbHasCompleted(dbObj)
  )
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamResultArrow", dbGetInfo_KazamResultArrow)
