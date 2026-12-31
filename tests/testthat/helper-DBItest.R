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
    # TODO: Remove when dbGetRowsAffected() is implemented
    # (the tests skip before clearing their result, which then stays open
    # on the shared connection, and the next query warns that it closes it)
    "send_query_immediate",
    "send_statement_trivial",
    "send_statement_immediate",
    # (dbExecute() asks dbGetRowsAffected() for its return value, so it skips:
    # later parts of these tests then read a table that the first part
    # could not write)
    "table_visible_in_other_connection",
    "begin_write_disconnect",
    "arrow_write_table_arrow_visible_in_other_connection",
    # TODO: Remove when dbExistsTable() is implemented
    # (the template's method turns any error of dbGetQuery() into FALSE,
    # also for a closed or invalid connection)
    "exists_table_closed_connection",
    "exists_table_invalid_connection",
    # (the template's method always returns FALSE, because the Kazam server
    # does not support the COUNT(*) that it queries)
    "exists_table_1",
    "exists_table_temporary",
    "exists_table_error",
    "exists_table_name",
    "begin_write_commit",
    # (dbWriteTable() needs dbExistsTable() to create a missing table
    # when appending)
    "append_table_new",
    # (the default dbWriteTableArrow() asks dbExistsTable()
    # whether to create the table, and creates it again)
    "arrow_write_table_arrow_value_subset",
    "arrow_write_table_arrow_value_shuffle",
    "arrow_write_table_arrow_value_shuffle_subset",
    "arrow_write_table_arrow_overwrite",
    "arrow_write_table_arrow_append",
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
    NULL
  )
)
