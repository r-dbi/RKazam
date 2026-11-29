#' @rdname DBI
#' @inheritParams DBI::dbConnect
#' @param dbname The name of the database.
#'   Connections to the same name share the same database.
#'   The default, `":memory:"`, gives each connection a private database of its own.
#' @param bigint How to return 64-bit integers:
#'   `"numeric"` (the default), `"integer"`,
#'   `"integer64"` (needs the bit64 package), or `"character"`.
#' @usage NULL
dbConnect_KazamDriver <- function(
    drv, dbname = ":memory:", ...,
    bigint = c("numeric", "integer", "integer64", "character")) {
  if (!is.character(dbname) || length(dbname) != 1 || is.na(dbname)) {
    stop("`dbname` must be a single string.", call. = FALSE)
  }
  bigint <- match.arg(bigint)
  if (bigint == "integer64" && !requireNamespace("bit64", quietly = TRUE)) {
    stop("`bigint = \"integer64\"` needs the bit64 package.", call. = FALSE)
  }
  KazamConnection(dbname, glue_connect(dbname, bigint))
}
#' @rdname DBI
#' @export
setMethod("dbConnect", "KazamDriver", dbConnect_KazamDriver)
