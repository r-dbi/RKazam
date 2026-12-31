if (requireNamespace("DBItest", quietly = TRUE)) DBItest::make_context(
  Kazam(),
  # A named database, shared by all connections of the test run like a file:
  # some tests check that a table written through one connection
  # is visible in another one (and a temporary table is not).
  # Each connection to ":memory:" would get a private database instead.
  list(dbname = "DBItest"),
  tweaks = suppressWarnings(DBItest::tweaks(
    # The Kazam server's SQL, which duckdb also understands:
    # typed literals are written as casts, placeholders as ? or $1.
    date_cast = function(x) paste0("CAST('", x, "' AS DATE)"),
    time_cast = function(x) paste0("CAST('", x, "' AS TIME)"),
    timestamp_cast = function(x) paste0("CAST('", x, "' AS TIMESTAMP)"),
    blob_cast = function(x) paste0("CAST(", x, " AS BLOB)"),
    placeholder_pattern = c("?", "$1"),
    dbitest_version = "1.9.0"
  )),
  name = "RKazam",
  default_skip = c(
    # TODO: Understand why test fails in R < 3.6
    if (getRversion() < "3.6") "connect_format",
    # Fails with older DBItest
    if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
    # The Arrow methods need nanoarrow, which is only suggested;
    # the "stream_bind" tests call dbBindArrow() for an ordinary result
    if (!requireNamespace("nanoarrow", quietly = TRUE)) c(".*arrow.*", "stream_bind_.*"),
    # `bigint = "integer64"` needs bit64, which is only suggested
    if (!requireNamespace("bit64", quietly = TRUE)) "connect_bigint_integer64",
    # Kazam server: BIGINT is stored as a double, exact only up to 2^53,
    # so 64-bit integers beyond that cannot be returned without loss
    "data_64_bit_lossless",
    # Kazam returns BIGINT as numeric by default (`bigint = "numeric"`),
    # which as.character() writes in scientific notation for 1e15,
    # not as the full decimal representation these tests expect
    "roundtrip_64_bit_character",
    "append_roundtrip_64_bit_character",
    # nanoarrow keeps timestamps in microseconds as 64-bit integers:
    # before version 0.10.0, converting those after the year 2255 to POSIXct (a double)
    # warned about a possible loss of precision, both in dbAppendTableArrow()
    # and when the table is read back
    if (
      requireNamespace("nanoarrow", quietly = TRUE) &&
        utils::packageVersion("nanoarrow") < "0.10.0"
    ) {
      c(
        "arrow_write_table_arrow_roundtrip_timestamp_extended",
        "arrow_append_table_arrow_roundtrip_timestamp_extended"
      )
    },
    # TODO: Remove when dbIsValid(ResultArrow) is implemented:
    # the test skips there, its second result stays open
    # on the shared connection, and the next test warns
    "arrow_send_query_only_one_result_set",
    # TODO: Remove when dbGetRowsAffected(ResultArrow) is implemented:
    # the test skips there without clearing its result,
    # and the next test warns
    "arrow_send_query_immediate",
    # TODO: Remove when dbBind(ResultArrow) is implemented:
    # the test skips there, and its clean-up warns about the open result
    "arrow_send_query_schema_stable",
    NULL
  )
)
