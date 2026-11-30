if (dbitest_enabled() && requireNamespace("duckdb", quietly = TRUE)) {
  make_duckdb_context()
  DBItest::test_all()
}
