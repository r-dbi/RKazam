if (dbitest_enabled() && requireNamespace("duckdb", quietly = TRUE)) {
  make_duckdb_context()
  # DBItest keeps the context created last as its default:
  # restore the Kazam one for DBItest::test_some() and later test files.
  tryCatch(DBItest::test_all(), finally = make_kazam_context())
}
