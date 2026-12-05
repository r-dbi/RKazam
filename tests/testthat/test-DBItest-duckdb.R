# The primary run: the default engine, duckdb.
if (dbitest_enabled()) {
  make_duckdb_context()
  DBItest::test_all()
}
