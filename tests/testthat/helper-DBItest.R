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
    # Time differences are stored as INTERVAL, the type the store binds them as.
    # nanoarrow can't convert Arrow intervals to R,
    # so the Arrow round trip fails (also skipped by the duckdb package).
    "arrow_write_table_arrow_roundtrip_time",
    "arrow_append_table_arrow_roundtrip_time",
    # Arrow carries timestamps as 64-bit integers,
    # converting timestamps far from 1970 back to R doubles warns about precision
    # (also skipped by the duckdb package).
    "arrow_write_table_arrow_roundtrip_timestamp_extended",
    "arrow_append_table_arrow_roundtrip_timestamp_extended",
    # TODO: Understand why test fails in R < 3.6
    if (getRversion() < "3.6") "connect_format",
    # Fails with older DBItest
    if (utils::packageVersion("DBItest") < "1.7.2") "reexport",
    NULL
  )
)
