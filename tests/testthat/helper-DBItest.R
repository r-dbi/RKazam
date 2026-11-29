if (requireNamespace("DBItest", quietly = TRUE)) DBItest::make_context(
  Kazam(),
  # A file, not an in-memory database:
  # several tests check that a table is visible from a second connection.
  list(dbname = tempfile("DBItest", fileext = ".duckdb")),
  tweaks = suppressWarnings(DBItest::tweaks(
    dbitest_version = "1.9.0"
  )),
  name = "RKazam",
  default_skip = c(
    # TODO: Understand why test fails in R < 3.6
    if (getRversion() < "3.6") "connect_format",
    # Fails with older DBItest
    if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
    NULL
  )
)
