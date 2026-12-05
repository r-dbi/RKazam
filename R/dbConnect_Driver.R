#' @rdname DBI
#' @inheritParams DBI::dbConnect
#' @param dbname The name of the database.
#'   Connections to the same name with the same `engine` share the same database,
#'   which lives in memory as long as the R process.
#'   The default, `":memory:"`, gives each connection a private database of its own.
#' @param bigint How to return 64-bit integers:
#'   `"numeric"` (the default), which warns for values of 2^53 or more
#'   in absolute value, because doubles are not exact beyond that;
#'   `"integer"`, which gives `NA` without a warning for values
#'   beyond the 32-bit range, as the DBI specification asks;
#'   `"integer64"` (needs the bit64 package); or `"character"`.
#' @param engine The engine that runs the queries, behind the same DBI methods:
#'   - `"duckdb"` (the default) wraps the duckdb package,
#'     an embedded database, behind the API of the Kazam client
#'     (`R/duckdb.R`).
#'     This is what a real back end does: it binds a native database library.
#'     Without the bit64 package, duckdb returns BIGINT values as doubles,
#'     which then count as DOUBLE, so only the default `bigint = "numeric"`
#'     works; other values of `bigint` are an error.
#'   - `"kazam"` uses the home-grown Kazam client and server written in R
#'     (`R/kazam-client.R` and `R/kazam-server.R`).
#'     It supports only the SQL that the DBItest suite needs,
#'     and stores BIGINT values as doubles, exact only up to 2^53.
#'     It is kept to show how a client talks to a server.
#' @usage NULL
dbConnect_KazamDriver <- function(
    drv, dbname = ":memory:", ...,
    bigint = c("numeric", "integer", "integer64", "character"),
    engine = c("duckdb", "kazam")) {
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
  if (bigint == "integer64" && !glue_has_bit64()) {
    stop("`bigint = \"integer64\"` needs the bit64 package.", call. = FALSE)
  }
  engine_choices <- eval(formals()$engine)
  if (identical(engine, engine_choices)) {
    engine <- engine_choices[[1]]
  }
  if (
    !is.character(engine) ||
      length(engine) != 1 ||
      is.na(engine) ||
      !(engine %in% engine_choices)
  ) {
    stop(
      "`engine` must be one of ",
      paste0('"', engine_choices, '"', collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  # Without bit64, duckdb returns BIGINT as doubles, see duckdb_client_bigint():
  # the glue could not tell them from DOUBLE values and convert them as asked.
  if (engine == "duckdb" && bigint != "numeric" && !glue_has_bit64()) {
    stop(
      "`bigint = \"", bigint, "\"` with `engine = \"duckdb\"` needs the bit64 package: ",
      "install it, or use `engine = \"kazam\"`.",
      call. = FALSE
    )
  }
  KazamConnection(dbname, glue_connect(dbname, bigint, engine))
}
#' @rdname DBI
#' @export
setMethod("dbConnect", "KazamDriver", dbConnect_KazamDriver)
