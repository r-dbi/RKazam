#' @rdname DBI
#' @inheritParams DBI::dbConnect
#' @param dbname The path to the database file,
#'   or `":memory:"` (the default) for an in-memory database
#'   that lives as long as the connection.
#' @param bigint How to return 64-bit integers, see [DBI::dbConnect()].
#' @usage NULL
dbConnect_KazamDriver <- function(drv, dbname = ":memory:", ...,
                                  bigint = c("integer64", "integer", "numeric", "character")) {
  if (!is.character(dbname) || length(dbname) != 1L || is.na(dbname)) {
    stop("`dbname` must be a string.", call. = FALSE)
  }
  bigint <- match.arg(bigint)

  # The data lives in an SQLite database, opened with RSQLite.
  # A back end for a real database would open a network connection
  # or a handle to a native library here.
  store <- DBI::dbConnect(RSQLite::SQLite(), dbname = dbname, bigint = bigint)

  KazamConnection(dbname = dbname, store = store)
}
#' @rdname DBI
#' @export
setMethod("dbConnect", "KazamDriver", dbConnect_KazamDriver)
