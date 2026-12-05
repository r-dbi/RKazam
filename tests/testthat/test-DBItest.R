# The same suite for the home-grown Kazam engine (`engine = "kazam"`).
if (dbitest_enabled()) {
  make_kazam_context()
  # DBItest keeps the context created last as its default:
  # restore the duckdb one for DBItest::test_some() and later test files.
  tryCatch(DBItest::test_all(), finally = make_duckdb_context())
}
