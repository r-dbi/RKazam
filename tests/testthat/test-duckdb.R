test_that("duckdb_client_connect() gives :memory: a private database", {
  skip_if_not_installed("duckdb")
  con1 <- duckdb_client_connect(":memory:")
  con2 <- duckdb_client_connect(":memory:")
  on.exit({
    duckdb_client_disconnect(con1)
    duckdb_client_disconnect(con2)
  })
  expect_s3_class(con1, "duckdb_client_connection")
  expect_identical(con1$dbname, ":memory:")

  DBI::dbExecute(con1$connection, "CREATE TABLE t (a INTEGER)")
  expect_identical(DBI::dbListTables(con2$connection), character())
})

test_that("duckdb_client_connect() shares a named database, also after all close", {
  skip_if_not_installed("duckdb")
  con1 <- duckdb_client_connect("test-duckdb-shared")
  DBI::dbExecute(con1$connection, "CREATE TABLE shared (a INTEGER)")
  con2 <- duckdb_client_connect("test-duckdb-shared")
  expect_true("shared" %in% DBI::dbListTables(con2$connection))
  duckdb_client_disconnect(con1)
  duckdb_client_disconnect(con2)

  # The database outlives its connections, like a file.
  con3 <- duckdb_client_connect("test-duckdb-shared")
  on.exit(duckdb_client_disconnect(con3))
  expect_true("shared" %in% DBI::dbListTables(con3$connection))
})

test_that("duckdb_client_is_open() and duckdb_client_disconnect() follow the handle", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  expect_true(duckdb_client_is_open(con))
  copy <- unserialize(serialize(con, NULL))
  expect_false(duckdb_client_is_open(copy))
  # Closing a copy closes nothing.
  duckdb_client_disconnect(copy)
  expect_true(duckdb_client_is_open(con))

  duckdb_client_disconnect(con)
  expect_false(duckdb_client_is_open(con))
  # Disconnecting again does nothing.
  expect_silent(duckdb_client_disconnect(con))
})

test_that("duckdb_client_close_databases() shuts the named databases down", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect("test-duckdb-close")
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  duckdb_client_disconnect(con)
  keeper <- duckdb_client_databases[["test-duckdb-close"]]$keeper

  duckdb_client_close_databases()
  expect_false(DBI::dbIsValid(keeper))
  expect_identical(ls(duckdb_client_databases), character())

  # Connecting again starts a new, empty database of that name.
  con <- duckdb_client_connect("test-duckdb-close")
  on.exit(duckdb_client_disconnect(con))
  expect_identical(DBI::dbListTables(con$connection), character())
})

test_that("duckdb_client_server_version() reports the duckdb library's version", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  version <- duckdb_client_server_version(con)
  expect_type(version, "character")
  expect_identical(version, DBI::dbGetInfo(con$connection)$db.version)
})

test_that("duckdb_client_dbname() remembers the name of the database", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect("test-duckdb-dbname")
  on.exit(duckdb_client_disconnect(con))
  expect_identical(duckdb_client_dbname(con), "test-duckdb-dbname")
  private <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(private), add = TRUE)
  expect_identical(duckdb_client_dbname(private), ":memory:")
})

test_that("duckdb_client_close_databases() also closes hidden names and survives errors", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(".test-duckdb-hidden")
  duckdb_client_disconnect(con)
  # A database whose keeper cannot be closed must not stop the others.
  assign(
    "test-duckdb-broken",
    list(keeper = structure(list(), class = "not_a_connection")),
    envir = duckdb_client_databases
  )
  expect_silent(duckdb_client_close_databases())
  expect_identical(ls(duckdb_client_databases, all.names = TRUE), character())
})

test_that("duckdb_client_types() lists duckdb's types, including Kazam's", {
  skip_if_not_installed("duckdb")
  types <- duckdb_client_types()
  expect_type(types, "character")
  expect_true(all(c("HUGEINT", "UUID", "INTERVAL") %in% types))
  # The type names that the glue maps R classes to are all known to duckdb.
  expect_true(all(kazam_client_types() %in% types))
  # Asked once per process.
  expect_identical(duckdb_client_cache$types, types)
})
