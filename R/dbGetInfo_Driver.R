#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamDriver <- function(dbObj, ...) {
  list(
    # The version of this package
    driver.version = utils::packageVersion(utils::packageName()),
    # The version of the library that talks to the database,
    # here the SQLite library bundled with RSQLite
    client.version = package_version(RSQLite::rsqliteVersion()[[2]])
  )
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamDriver", dbGetInfo_KazamDriver)
