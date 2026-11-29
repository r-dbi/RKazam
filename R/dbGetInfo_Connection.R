#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamConnection <- function(dbObj, ...) {
  list(
    db.version = RSQLite::rsqliteVersion()[[2]],
    dbname = dbObj@dbname,
    # Not applicable for a local database: set to `NA`, as the specification requires
    username = NA_character_,
    host = NA_character_,
    port = NA_character_
  )
}
#' @rdname DBI
#' @export
setMethod("dbGetInfo", "KazamConnection", dbGetInfo_KazamConnection)
