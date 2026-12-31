#' @rdname DBI
#' @inheritParams DBI::dbConnect
#' @param dbname The name of the database.
#'   Connections to the same name share the same database,
#'   which lives in memory as long as the R process.
#'   The default, `":memory:"`, gives each connection a private database of its own.
#' @usage NULL
dbConnect_KazamDriver <- function(drv, dbname = ":memory:", ...) {
  if (!is.character(dbname) || length(dbname) != 1 || is.na(dbname)) {
    stop("`dbname` must be a single string.", call. = FALSE)
  }
  KazamConnection(dbname, glue_connect(dbname))
}
#' @rdname DBI
#' @export
setMethod("dbConnect", "KazamDriver", dbConnect_KazamDriver)
