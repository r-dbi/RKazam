#' @rdname DBI
#' @inheritParams DBI::dbConnect
#' @param dbname The name of the database.
#'   Connections to the same name share the same database,
#'   which lives in memory as long as the R process.
#'   The default, `":memory:"`, gives each connection a private database of its own.
#' @param bigint How to return 64-bit integers:
#'   `"numeric"` (the default), which warns for values of 2^53 or more
#'   in absolute value, because doubles are not exact beyond that;
#'   `"integer"`, which gives `NA` without a warning for values
#'   beyond the 32-bit range, as the DBI specification asks;
#'   `"integer64"` (needs the bit64 package); or `"character"`.
#' @usage NULL
dbConnect_KazamDriver <- function(
    drv, dbname = ":memory:", ...,
    bigint = c("numeric", "integer", "integer64", "character")) {
  if (!is.character(dbname) || length(dbname) != 1 || is.na(dbname)) {
    stop("`dbname` must be a single string.", call. = FALSE)
  }
  bigint_choices <- eval(formals()$bigint)
  if (identical(bigint, bigint_choices)) {
    bigint <- bigint_choices[[1]]
  }
  if (
    !is.character(bigint) ||
      length(bigint) != 1 ||
      is.na(bigint) ||
      !(bigint %in% bigint_choices)
  ) {
    stop(
      "`bigint` must be one of ",
      paste0('"', bigint_choices, '"', collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (bigint == "integer64" && !requireNamespace("bit64", quietly = TRUE)) {
    stop("`bigint = \"integer64\"` needs the bit64 package.", call. = FALSE)
  }
  KazamConnection(dbname, glue_connect(dbname, bigint))
}
#' @rdname DBI
#' @export
setMethod("dbConnect", "KazamDriver", dbConnect_KazamDriver)
