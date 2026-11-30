# DBItest runs its tests against one context at a time, the last one created.
# Each engine of dbConnect() gets a context of its own.
# The duckdb context is the default one, as duckdb is the default engine:
# loading the helpers creates it, for DBItest::test_some(),
# and test-DBItest-duckdb.R runs the suite with it.
# test-DBItest.R creates the Kazam context right before running the suite
# and restores the duckdb context afterwards, also if the run fails,
# so that neither file leaves its context to the other one.

# The Kazam server's SQL, which duckdb also understands:
# typed literals are written as casts, placeholders as ? or $1.
dbitest_tweaks <- function() {
  suppressWarnings(DBItest::tweaks(
    date_cast = function(x) paste0("CAST('", x, "' AS DATE)"),
    time_cast = function(x) paste0("CAST('", x, "' AS TIME)"),
    timestamp_cast = function(x) paste0("CAST('", x, "' AS TIMESTAMP)"),
    blob_cast = function(x) paste0("CAST(", x, " AS BLOB)"),
    placeholder_pattern = c("?", "$1"),
    dbitest_version = "1.9.0"
  ))
}

# Whether the DBItest suite runs at all.
dbitest_enabled <- function() {
  requireNamespace("DBItest", quietly = TRUE) &&
    identical(Sys.getenv("NOT_CRAN"), "true") &&
    utils::packageVersion("DBItest") >= "1.7.2"
}

# The default context: the default engine, duckdb.
make_duckdb_context <- function() {
  DBItest::make_context(
    Kazam(),
    # A named database, shared by all connections of the test run like a file:
    # some tests check that a table written through one connection
    # is visible in another one (and a temporary table is not).
    # Each connection to ":memory:" would get a private database instead.
    # The engine is spelled out, although it is the default,
    # to keep this context apart from the Kazam one.
    list(dbname = "DBItest", engine = "duckdb"),
    tweaks = dbitest_tweaks(),
    name = "RKazam",
    default_skip = c(
      # TODO: Understand why test fails in R < 3.6
      if (getRversion() < "3.6") "connect_format",
      # Fails with older DBItest
      if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
      # The Arrow methods need nanoarrow, which is only suggested
      if (!requireNamespace("nanoarrow", quietly = TRUE)) "arrow_.*",
      # With the default `bigint = "numeric"`, the glue returns BIGINT as a double,
      # which loses precision beyond 2^53.
      # Needed only while the default is numeric:
      # a duckdb context with `bigint = "integer64"` would likely pass.
      "data_64_bit_lossless",
      # The default `bigint = "numeric"` also returns BIGINT as a double,
      # which as.character() writes in scientific notation for 1e15,
      # as for the Kazam context below.
      "roundtrip_64_bit_character",
      "append_roundtrip_64_bit_character",
      # nanoarrow keeps timestamps in microseconds as 64-bit integers:
      # converting those after the year 2255 to POSIXct (a double) warns
      # about a possible loss of precision, both in DBI's default
      # dbAppendTableArrow() and when the table is read back,
      # as for the Kazam context below
      "arrow_write_table_arrow_roundtrip_timestamp_extended",
      "arrow_append_table_arrow_roundtrip_timestamp_extended",
      NULL
    )
  )
}

# The same suite, run through the home-grown Kazam engine,
# with the entries below where the Kazam engine differs.
make_kazam_context <- function() {
  DBItest::make_context(
    Kazam(),
    # Named, so that connections share a database, as for the duckdb context.
    # The engine must be given: duckdb is the default.
    list(dbname = "DBItest", engine = "kazam"),
    tweaks = dbitest_tweaks(),
    name = "RKazam-kazam",
    default_skip = c(
      # TODO: Understand why test fails in R < 3.6
      if (getRversion() < "3.6") "connect_format",
      # Fails with older DBItest
      if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
      # The Arrow methods need nanoarrow, which is only suggested
      if (!requireNamespace("nanoarrow", quietly = TRUE)) "arrow_.*",
      # Kazam server: BIGINT is stored as a double, exact only up to 2^53,
      # so 64-bit integers beyond that cannot be returned without loss
      "data_64_bit_lossless",
      # Kazam returns BIGINT as numeric by default (`bigint = "numeric"`),
      # which as.character() writes in scientific notation for 1e15,
      # not as the full decimal representation these tests expect
      "roundtrip_64_bit_character",
      "append_roundtrip_64_bit_character",
      # nanoarrow keeps timestamps in microseconds as 64-bit integers:
      # converting those after the year 2255 to POSIXct (a double) warns
      # about a possible loss of precision, both in DBI's default
      # dbAppendTableArrow() and when the table is read back
      "arrow_write_table_arrow_roundtrip_timestamp_extended",
      "arrow_append_table_arrow_roundtrip_timestamp_extended",
      NULL
    )
  )
}

if (requireNamespace("DBItest", quietly = TRUE)) {
  make_duckdb_context()
}
