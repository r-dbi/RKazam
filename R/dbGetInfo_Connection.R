#' @rdname DBI
#' @inheritParams DBI::dbGetInfo
#' @usage NULL
dbGetInfo_KazamConnection <- function(dbObj, ...) {
  list(
    # Asking the database for its version is the most reliable way
    db.version = DBI::dbGetQuery(kazam_store(dbObj), "SELECT library_version FROM pragma_version()")[[1]],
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
