# DBItest runs its tests against one context at a time, the last one created.
# Each engine of dbConnect() gets a context of its own:
# test-DBItest.R creates the Kazam context right before running the tests,
# test-DBItest-duckdb.R the duckdb one.
# Loading the helpers creates the Kazam context, for DBItest::test_some().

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

make_kazam_context <- function() {
  DBItest::make_context(
    Kazam(),
    # A named database, shared by all connections of the test run like a file:
    # some tests check that a table written through one connection
    # is visible in another one (and a temporary table is not).
    # Each connection to ":memory:" would get a private database instead.
    list(dbname = "DBItest"),
    tweaks = dbitest_tweaks(),
    name = "RKazam",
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

# The same suite, run through the duckdb engine.
# Methods whose glue has not been converted yet skip
# ("Not yet converted to duckdb"), so only the entries below are needed.
make_duckdb_context <- function() {
  DBItest::make_context(
    Kazam(),
    # Named, so that connections share a database, as for the Kazam engine.
    list(dbname = "DBItest", engine = "duckdb"),
    tweaks = dbitest_tweaks(),
    name = "RKazam-duckdb",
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
      # as for the Kazam context.
      "roundtrip_64_bit_character",
      "append_roundtrip_64_bit_character",
      # TODO: Remove when dbFetchArrowChunk() is converted to duckdb.
      # This test skips there with a result open on the shared connection,
      # so the next test's query warns "Closing the previous result set".
      "arrow_send_query_schema_stable",
      # TODO: Remove when dbFetchArrow() is converted to duckdb.
      # These tests skip there with a result open on the shared connection,
      # so the next test's query warns "Closing the previous result set".
      "arrow_send_query_trivial",
      "arrow_send_query_params",
      # TODO: Remove when dbCommit() is converted to duckdb.
      # These tests begin a transaction on the shared connection
      # and then skip at dbCommit(), and at dbRollback() in their clean-up:
      # the transaction would stay open for all later tests.
      # begin_write_commit's second part would also miss the committed row.
      "begin_commit_return_value",
      "begin_commit",
      "begin_begin",
      "begin_write_commit",
      "with_transaction_return_value",
      "with_transaction_success",
      "with_transaction_side_effects",
      # TODO: Remove when dbRollback() is converted to duckdb.
      # These tests begin a transaction on the shared connection
      # and then skip at dbRollback(), leaving the transaction open.
      "begin_rollback_return_value",
      "begin_rollback",
      "begin_write_rollback",
      "with_transaction_error_nested",
      "with_transaction_failure",
      "with_transaction_break",
      NULL
    )
  )
}

if (requireNamespace("DBItest", quietly = TRUE)) {
  make_kazam_context()
}
