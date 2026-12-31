if (requireNamespace("DBItest", quietly = TRUE)) DBItest::make_context(
  Kazam(),
  list(),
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
    # TODO: Remove when dbIsValid(Result) is implemented
    # (the test skips before clearing its second result, which then stays open
    # on the shared connection, and the next query warns that it closes it)
    "send_query_only_one_result_set",
    # TODO: Remove when dbGetRowsAffected() is implemented
    # (same reason: the test skips before clearing its result)
    "send_query_immediate",
    # TODO: Remove when dbExistsTable() is implemented
    # (the template's method turns any error of dbGetQuery() into FALSE,
    # also for a closed or invalid connection)
    "exists_table_closed_connection",
    "exists_table_invalid_connection",
    # TODO: Remove when dbWriteTable() is implemented
    # (later parts of these tests read a table that the first part could not write)
    "table_visible_in_other_connection",
    "begin_write_commit",
    "begin_write_disconnect",
    # TODO: Remove when dbSendStatement() is implemented
    # (later parts of these tests read a table that the first part could not create)
    "create_table_visible_in_other_connection",
    "arrow_create_table_arrow_visible_in_other_connection",
    "arrow_write_table_arrow_visible_in_other_connection",
    # `bigint = "integer64"` needs bit64, which is only suggested
    if (!requireNamespace("bit64", quietly = TRUE)) "connect_bigint_integer64",
    # Kazam server: BIGINT is stored as a double, exact only up to 2^53,
    # so 64-bit integers beyond that cannot be returned without loss
    "data_64_bit_lossless",
    NULL
  )
)
