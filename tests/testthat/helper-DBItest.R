if (requireNamespace("DBItest", quietly = TRUE)) DBItest::make_context(
  Kazam(),
  # A file, not an in-memory database:
  # several tests check that a table is visible from a second connection.
  list(dbname = tempfile("DBItest", fileext = ".duckdb")),
  tweaks = suppressWarnings(DBItest::tweaks(
    dbitest_version = "1.9.0",
    # DuckDB has no time() or timestamp() functions, it uses casts,
    # as in the DBItest setup of the duckdb package
    date_cast = function(x) sprintf("CAST('%s' AS DATE)", x),
    time_cast = function(x) sprintf("CAST('%s' AS TIME)", x),
    timestamp_cast = function(x) sprintf("CAST('%s' AS TIMESTAMP)", x),
    blob_cast = function(x) sprintf("%s::BLOB", x),
    # DuckDB supports positional placeholders, `?` and `$1`.
    # Its R client rejects named parameters, so `$name` is not tested.
    placeholder_pattern = c("?", "$1")
  )),
  name = "RKazam",
  default_skip = c(
    # TODO: Remove when the table helpers are implemented
    "exists_table_.*",
    "remove_table_temporary_arg",
    "append_table_new",
    "append_roundtrip_factor",
    # TODO: Remove when transactions are implemented
    "begin_write_commit_2",
    # TODO: Understand why test fails in R < 3.6
    if (getRversion() < "3.6") "connect_format",
    # Fails with older DBItest
    if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
    NULL
  )
)
