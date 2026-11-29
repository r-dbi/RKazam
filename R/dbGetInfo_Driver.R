#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamDriver <- function(dbObj, ...) {
  list(
    # The version of this package
    driver.version = utils::packageVersion(utils::packageName()),
    # The version of the client library that talks to the database,
    # here the duckdb R package
    client.version = utils::packageVersion("duckdb")
  )
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamDriver", dbGetInfo_KazamDriver)
