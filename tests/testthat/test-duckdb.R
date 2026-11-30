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

test_that("duckdb_client_prepare() and duckdb_client_execute() describe a query", {
  skip_if_not_installed("duckdb")
  # BIGINT is told from DOUBLE by duckdb's integer64 values.
  skip_if_not_installed("bit64")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(
    con,
    paste(
      "SELECT 1 AS a, CAST(2 AS BIGINT) AS b, 1.5 AS c, 'x' AS d, TRUE AS e,",
      "CAST('2020-01-01' AS DATE) AS f, CAST('12:00:00' AS TIME) AS g,",
      "CAST('2020-01-01 12:00:00' AS TIMESTAMP) AS h, CAST(X'01' AS BLOB) AS i"
    )
  )
  expect_s3_class(stmt, "duckdb_client_statement")
  expect_identical(duckdb_client_n_params(stmt), 0L)
  expect_null(stmt$columns)
  expect_false(stmt$completed)

  duckdb_client_execute(stmt)
  expect_identical(stmt$columns$names, letters[1:9])
  expect_identical(
    stmt$columns$types,
    c(
      "INTEGER",
      "BIGINT",
      "DOUBLE",
      "VARCHAR",
      "BOOLEAN",
      "DATE",
      "TIME",
      "TIMESTAMP",
      "BLOB"
    )
  )
  expect_false(stmt$completed)
  expect_identical(stmt$rows_affected, 0L)

  duckdb_client_finalize(stmt)
  expect_null(stmt$result)
  expect_silent(duckdb_client_finalize(stmt))
  expect_error(duckdb_client_execute(stmt), "finalized")
})

test_that("duckdb_client_execute() runs a statement, also again", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  stmt <- duckdb_client_prepare(con, "INSERT INTO t VALUES (1), (2)")
  duckdb_client_execute(stmt)
  expect_identical(stmt$columns, list(names = character(), types = character()))
  expect_true(stmt$completed)
  expect_identical(stmt$rows_affected, 2L)

  # duckdb ran it once when preparing, and once more now.
  duckdb_client_execute(stmt)
  expect_identical(stmt$rows_affected, 2L)
  expect_identical(
    DBI::dbGetQuery(con$connection, "SELECT * FROM t")$a,
    c(1L, 2L, 1L, 2L)
  )
  duckdb_client_finalize(stmt)
})

test_that("duckdb_client_prepare() counts placeholders and refuses closed connections", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  stmt <- duckdb_client_prepare(con, "SELECT ? AS a, $2 AS b")
  expect_identical(duckdb_client_n_params(stmt), 2L)
  expect_error(duckdb_client_execute(stmt), "No values have been bound")
  expect_error(duckdb_client_prepare(con, "SELLECT"), "SELLECT")

  duckdb_client_disconnect(con)
  expect_error(duckdb_client_prepare(con, "SELECT 1"), "closed")
  # Finalizing after the connection has closed does nothing.
  expect_silent(duckdb_client_finalize(stmt))
  expect_null(stmt$result)
})

test_that("duckdb_client_execute() describes rows of statements other than SELECT", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER, b VARCHAR)")
  describe <- function(sql) {
    stmt <- duckdb_client_prepare(con, sql)
    on.exit(duckdb_client_finalize(stmt))
    duckdb_client_execute(stmt)
    expect_false(stmt$completed)
    stmt$columns
  }
  expect_identical(
    describe("INSERT INTO t VALUES (1, 'x') RETURNING a, b"),
    list(names = c("a", "b"), types = c("INTEGER", "VARCHAR"))
  )
  expect_identical(
    describe("PRAGMA table_info('t')")$names[1:3],
    c("cid", "name", "type")
  )
  expect_identical(
    describe("EXPLAIN SELECT 1")$types,
    c("VARCHAR", "VARCHAR")
  )
})

test_that("duckdb_client_column_type() maps duckdb's R classes or refuses", {
  expect_identical(duckdb_client_column_type("numeric", 1.5), "DOUBLE")
  expect_identical(duckdb_client_column_type("factor", factor("a")), "VARCHAR")
  expect_identical(duckdb_client_column_type("raw", list(as.raw(1))), "BLOB")
  # Types that duckdb does not know before binding come from the values.
  expect_identical(duckdb_client_column_type("unknown", 1L), "INTEGER")
  expect_identical(
    duckdb_client_column_type("unknown", list(as.raw(1), NULL)),
    "BLOB"
  )
  expect_error(
    duckdb_client_column_type("unknown", list(1)),
    "Unsupported duckdb column type: list"
  )
  expect_error(
    duckdb_client_column_type("data.frame", data.frame(a = 1)),
    "Unsupported duckdb column type"
  )
})

test_that("a query with placeholders is prepared with its metadata", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT CAST($1 AS INTEGER) AS a, 2 AS b")
  expect_identical(duckdb_client_n_params(stmt), 1L)
  expect_identical(stmt$result@stmt_lst$names, c("a", "b"))
  expect_identical(stmt$result@stmt_lst$rtypes, c("integer", "integer"))
  duckdb_client_finalize(stmt)
})

test_that("duckdb_client_execute() refuses columns without a Kazam type", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  for (sql in c("SELECT [1, 2] AS a", "SELECT {'x': 1} AS a")) {
    stmt <- duckdb_client_prepare(con, sql)
    expect_error(duckdb_client_execute(stmt), "Unsupported duckdb column type")
    duckdb_client_finalize(stmt)
  }
})

test_that("duckdb_client_prepare() refuses more than one statement", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  expect_error(
    duckdb_client_prepare(con, "CREATE TABLE t (a INTEGER); SELECT 2"),
    "Only one SQL statement"
  )
  # Nothing has run.
  expect_identical(DBI::dbListTables(con$connection), character())
})

test_that("duckdb_client_is_multi_statement() scans SQL like duckdb's lexer", {
  single <- c(
    "",
    "SELECT 1",
    "SELECT 1;",
    "SELECT 1; ",
    "select 1;;",
    "select 1; ;",
    "SELECT 1; -- done",
    "SELECT 1; /* done */ ",
    "SELECT 1;\n-- trailing\n/* more */",
    "SELECT 'a;b' AS \"c;d\"",
    "SELECT 'a'';' AS a",
    "SELECT \"a\"\";\" FROM t",
    "SELECT 1 -- ; SELECT 2",
    "SELECT 1 --; SELECT 2\n",
    "SELECT 1 /* ; SELECT 2 */",
    "/* /* */ ; select 2 */ select 1",
    "select $$a;b$$",
    "select $x$a;$$b$x$",
    "select E'a\\'b;c'",
    "select e'a\\\\'",
    "SELECT $1; ",
    "SELECT '\u00e4;\u00f6'",
    # Unterminated: duckdb reports the syntax error.
    "SELECT 'unterminated; SELECT 2",
    "SELECT \"unterminated; SELECT 2",
    "SELECT /* unterminated; SELECT 2",
    "SELECT $$unterminated; SELECT 2"
  )
  multi <- c(
    "SELECT 1; SELECT 2",
    "SELECT 1;\nSELECT 2",
    "select 1; ; select 2",
    "select 1 -- it's\n; select 'x'",
    "/* ' */ select 1; select 'x'",
    "select 1 /* \" */; select \"a\"",
    "SELECT 1 /* a */ ; /* b */ SELECT 2",
    "select $$a$$; select 2",
    "select $x$a$x$; select 2",
    "select E'a\\'b'; select 2",
    "select 'a''b'; select 2",
    "select \"a\"\"b\"; select 2",
    "select $1; select $2"
  )
  for (sql in single) {
    expect_false(duckdb_client_is_multi_statement(sql), label = sql)
  }
  for (sql in multi) {
    expect_true(duckdb_client_is_multi_statement(sql), label = sql)
  }
})

test_that("BIGINT is reported as DOUBLE without bit64", {
  skip_if_not_installed("duckdb")
  local_mocked_bindings(duckdb_client_bigint = function() "numeric")
  con <- duckdb_client_connect(":memory:")
  # add = TRUE keeps the clean-up of local_mocked_bindings().
  on.exit(duckdb_client_disconnect(con), add = TRUE)
  stmt <- duckdb_client_prepare(con, "SELECT CAST(2 AS BIGINT) AS a")
  duckdb_client_execute(stmt)
  expect_identical(stmt$columns$types, "DOUBLE")
  duckdb_client_finalize(stmt)
})

test_that("duckdb_client_bigint() asks for integer64 only with bit64", {
  expect_identical(
    duckdb_client_bigint(),
    if (requireNamespace("bit64", quietly = TRUE)) "integer64" else "numeric"
  )
})

test_that("duckdb's errors look like the Kazam client's", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  syntax <- tryCatch(duckdb_client_prepare(con, "SELLECT"), error = identity)
  runtime <- tryCatch(
    duckdb_client_prepare(con, "SELECT CAST('a' AS INTEGER)"),
    error = identity
  )
  for (e in list(syntax, runtime)) {
    expect_s3_class(e, "simpleError")
    expect_null(conditionCall(e))
    expect_no_match(conditionMessage(e), "Context|Error type")
  }
  expect_match(conditionMessage(syntax), "^Parser Error: .*SELLECT")
  expect_match(conditionMessage(runtime), "^Conversion Error: ")
})

test_that("duckdb_client_fetch() returns typed columns in chunks", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("bit64")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(
    con,
    paste(
      "SELECT a, b AS a, c FROM (VALUES",
      "(1, CAST(1234567890123456789 AS BIGINT), 'x'),",
      "(2, NULL, NULL), (3, 3, 'z')) AS t (a, b, c)"
    )
  )
  expect_error(duckdb_client_columns(stmt), "not been executed")
  duckdb_client_execute(stmt)
  # Names come back as duckdb sends them, duplicates included.
  expect_identical(
    duckdb_client_columns(stmt),
    list(names = c("a", "a", "c"), types = c("INTEGER", "BIGINT", "VARCHAR"))
  )

  chunk <- duckdb_client_fetch(stmt, 2)
  expect_identical(chunk$names, c("a", "a", "c"))
  expect_identical(chunk$nrow, 2L)
  expect_identical(chunk$columns[[1]], 1:2)
  # BIGINT stays exact, for the glue to convert.
  expect_identical(
    chunk$columns[[2]],
    bit64::as.integer64(c("1234567890123456789", NA))
  )
  expect_identical(chunk$columns[[3]], c("x", NA))
  expect_false(stmt$completed)
  expect_identical(stmt$row_count, 2L)

  chunk <- duckdb_client_fetch(stmt, -1)
  expect_identical(chunk$nrow, 1L)
  expect_true(stmt$completed)
  expect_identical(stmt$row_count, 3L)
  # After the end, a fetch gives zero rows of the same columns.
  chunk <- duckdb_client_fetch(stmt, 10)
  expect_identical(chunk$nrow, 0L)
  expect_identical(chunk$columns[[1]], integer())

  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_fetch(stmt, 1), "finalized")
  expect_error(duckdb_client_columns(stmt), "finalized")
})

test_that("duckdb_client_fetch() completes a result without rows only when fetched", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a WHERE FALSE")
  duckdb_client_execute(stmt)
  expect_false(stmt$completed)
  chunk <- duckdb_client_fetch(stmt, -1)
  expect_identical(chunk$nrow, 0L)
  expect_true(stmt$completed)
  duckdb_client_finalize(stmt)
})

test_that("duckdb_client_has_completed() turns TRUE once a fetch reaches the end", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT * FROM range(3)")
  duckdb_client_execute(stmt)
  expect_false(duckdb_client_has_completed(stmt))
  duckdb_client_fetch(stmt, 2)
  expect_false(duckdb_client_has_completed(stmt))
  duckdb_client_fetch(stmt, -1)
  expect_true(duckdb_client_has_completed(stmt))
  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_has_completed(stmt), "finalized")

  # A statement without a result set is complete right after executing.
  stmt <- duckdb_client_prepare(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  duckdb_client_execute(stmt)
  expect_true(duckdb_client_has_completed(stmt))
  duckdb_client_finalize(stmt)
})

test_that("dbHasCompleted() follows fetching on a duckdb result", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT * FROM range(3)")
  expect_false(DBI::dbHasCompleted(res))
  DBI::dbFetch(res, n = 2)
  expect_false(DBI::dbHasCompleted(res))
  DBI::dbFetch(res)
  expect_true(DBI::dbHasCompleted(res))
  DBI::dbClearResult(res)
  expect_error(DBI::dbHasCompleted(res), "cleared")

  res <- DBI::dbSendStatement(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_true(DBI::dbHasCompleted(res))
  DBI::dbClearResult(res)
})

test_that("duckdb_client_statement_is_open() is FALSE once finalized or disconnected", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a")
  expect_true(duckdb_client_statement_is_open(stmt))
  duckdb_client_finalize(stmt)
  expect_false(duckdb_client_statement_is_open(stmt))

  # A statement cannot outlive its connection.
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a")
  duckdb_client_disconnect(con)
  expect_false(duckdb_client_statement_is_open(stmt))
})

test_that("dbIsValid() on a duckdb result follows clearing and disconnecting", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_true(DBI::dbIsValid(res))
  DBI::dbClearResult(res)
  expect_false(DBI::dbIsValid(res))

  res <- DBI::dbSendStatement(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_true(DBI::dbIsValid(res))
  DBI::dbClearResult(res)

  # Arrow results share the glue.
  skip_if_not_installed("nanoarrow")
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_true(DBI::dbIsValid(res))
  DBI::dbClearResult(res)
  expect_false(DBI::dbIsValid(res))

  # A result cannot outlive its connection.
  con2 <- DBI::dbConnect(Kazam(), engine = "duckdb")
  res <- DBI::dbSendQuery(con2, "SELECT 1 AS a")
  expect_warning(DBI::dbDisconnect(con2), "open result")
  expect_false(DBI::dbIsValid(res))
})

test_that("duckdb_client_sql() returns the prepared SQL until finalized", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a")
  expect_identical(duckdb_client_sql(stmt), "SELECT 1 AS a")
  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_sql(stmt), "finalized")
})

test_that("dbGetStatement() on a duckdb result returns the SQL until cleared", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetStatement(res), "SELECT 1 AS a")
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetStatement(res), "cleared")

  res <- DBI::dbSendStatement(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_identical(
    DBI::dbGetStatement(res),
    "CREATE TEMPORARY TABLE t (a INTEGER)"
  )
  DBI::dbClearResult(res)

  # Arrow results share the glue.
  skip_if_not_installed("nanoarrow")
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetStatement(res), "SELECT 1 AS a")
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetStatement(res), "cleared")
})

test_that("duckdb_client_row_count() counts fetched rows until finalized", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT * FROM range(3)")
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_row_count(stmt), 0L)
  duckdb_client_fetch(stmt, 2)
  expect_identical(duckdb_client_row_count(stmt), 2L)
  duckdb_client_fetch(stmt, -1)
  expect_identical(duckdb_client_row_count(stmt), 3L)
  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_row_count(stmt), "finalized")
})

test_that("dbGetRowCount() on a duckdb result counts fetched rows until cleared", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT * FROM range(3)")
  expect_identical(DBI::dbGetRowCount(res), 0L)
  DBI::dbFetch(res, n = 2)
  expect_identical(DBI::dbGetRowCount(res), 2L)
  DBI::dbFetch(res)
  expect_identical(DBI::dbGetRowCount(res), 3L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowCount(res), "cleared")

  # A statement returns no rows.
  res <- DBI::dbSendStatement(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_identical(DBI::dbGetRowCount(res), 0L)
  DBI::dbClearResult(res)

  # Arrow results share the glue.
  skip_if_not_installed("nanoarrow")
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetRowCount(res), 0L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowCount(res), "cleared")
})

test_that("dbColumnInfo() on a duckdb result names the classes dbFetch() returns", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb", bigint = "character")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(
    con,
    paste(
      "SELECT TRUE AS b, 1 AS i, 1.5 AS d, 'x' AS s,",
      "CAST('2020-01-01' AS DATE) AS dt, CAST('12:00:00' AS TIME) AS t,",
      "CAST('2020-01-01 12:00:00' AS TIMESTAMP) AS ts, CAST(1 AS BIGINT) AS bi"
    )
  )
  info <- DBI::dbColumnInfo(res)
  expect_identical(names(info), c("name", "type"))
  expect_identical(info$name, c("b", "i", "d", "s", "dt", "t", "ts", "bi"))
  data <- DBI::dbFetch(res)
  expect_identical(
    info$type,
    unname(vapply(data, function(x) class(x)[[1]], ""))
  )
  # The bigint setting of the connection decides the class of BIGINT.
  expect_identical(info$type[[8]], "character")
  DBI::dbClearResult(res)
  expect_error(DBI::dbColumnInfo(res), "cleared")

  # A statement has no columns.
  res <- DBI::dbSendStatement(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_identical(nrow(DBI::dbColumnInfo(res)), 0L)
  DBI::dbClearResult(res)
})

test_that("duckdb_client_column_value() turns factors into strings", {
  expect_identical(duckdb_client_column_value("VARCHAR", factor("a")), "a")
  expect_identical(duckdb_client_column_value("INTEGER", 1L), 1L)
  # BIGINT is a double without bit64; the glue converts both.
  expect_identical(duckdb_client_column_value("BIGINT", 1e10), 1e10)
})

test_that("duckdb_client_finalize() clears the duckdb result, once", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a")
  result <- stmt$result
  expect_true(DBI::dbIsValid(result))
  duckdb_client_finalize(stmt)
  expect_null(stmt$result)
  expect_false(DBI::dbIsValid(result))
  # Finalizing again does nothing, also after the connection is gone.
  expect_no_warning(duckdb_client_finalize(stmt))
  stmt <- duckdb_client_prepare(con, "SELECT 1 AS a")
  duckdb_client_disconnect(con)
  expect_no_warning(duckdb_client_finalize(stmt))
  expect_null(stmt$result)
})

test_that("dbClearResult() finalizes a duckdb result, once", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  stmt <- res@state$statement
  expect_invisible(expect_true(DBI::dbClearResult(res)))
  expect_null(stmt$result)
  expect_null(con@state$result)
  expect_error(DBI::dbFetch(res), "cleared")
  expect_warning(DBI::dbClearResult(res), "already been cleared")
  # The connection has no open result left: the next query does not warn.
  expect_no_warning(res <- DBI::dbSendQuery(con, "SELECT 2 AS b"))
  DBI::dbClearResult(res)
})

test_that("an open duckdb result is finalized by the next query and by disconnecting", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  res1 <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  stmt1 <- res1@state$statement
  expect_warning(
    res2 <- DBI::dbSendQuery(con, "SELECT 2 AS b"),
    "Closing the previous result set"
  )
  expect_null(stmt1$result)
  stmt2 <- res2@state$statement
  expect_warning(DBI::dbDisconnect(con), "open result set")
  expect_null(stmt2$result)
})

test_that("duckdb_client_rows_affected() reports changed rows until finalized", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "CREATE TABLE t AS SELECT * FROM range(3)")
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_rows_affected(stmt), 3L)
  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_rows_affected(stmt), "finalized")

  # A query changes no rows.
  stmt <- duckdb_client_prepare(con, "SELECT * FROM t")
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_rows_affected(stmt), 0L)
  duckdb_client_finalize(stmt)
})

test_that("dbGetRowsAffected() on a duckdb result reports changed rows until cleared", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  res <- DBI::dbSendStatement(con, "INSERT INTO t VALUES (1), (2)")
  expect_identical(DBI::dbGetRowsAffected(res), 2L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowsAffected(res), "cleared")
  expect_identical(DBI::dbExecute(con, "DELETE FROM t WHERE a = 1"), 1L)

  # A query changes no rows.
  res <- DBI::dbSendQuery(con, "SELECT * FROM t")
  expect_identical(DBI::dbGetRowsAffected(res), 0L)
  DBI::dbClearResult(res)

  # Arrow results share the glue.
  skip_if_not_installed("nanoarrow")
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetRowsAffected(res), 0L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowsAffected(res), "cleared")
})

test_that("duckdb_client_bind() binds typed values for the next execution", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  stmt <- duckdb_client_prepare(con, "SELECT ? AS a, ? AS b")
  duckdb_client_bind(
    stmt,
    list(
      list(type = "INTEGER", value = 1:2),
      list(type = "VARCHAR", value = c("x", NA))
    )
  )
  # Nothing has run yet.
  expect_null(stmt$columns)
  duckdb_client_execute(stmt)
  expect_identical(
    duckdb_client_columns(stmt),
    list(names = c("a", "b"), types = c("INTEGER", "VARCHAR"))
  )
  # A batch stacks the rows of each set of values.
  chunk <- duckdb_client_fetch(stmt, -1)
  expect_identical(chunk$columns, list(1:2, c("x", NA)))
  expect_true(duckdb_client_has_completed(stmt))

  # Binding again starts over.
  duckdb_client_bind(
    stmt,
    list(
      list(type = "INTEGER", value = 3L),
      list(type = "VARCHAR", value = "z")
    )
  )
  expect_identical(duckdb_client_row_count(stmt), 0L)
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_fetch(stmt, -1)$columns, list(3L, "z"))

  # An empty batch runs the query without values and returns no rows.
  duckdb_client_bind(
    stmt,
    list(
      list(type = "DOUBLE", value = double()),
      list(type = "VARCHAR", value = character())
    )
  )
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_columns(stmt)$types, c("DOUBLE", "VARCHAR"))
  chunk <- duckdb_client_fetch(stmt, -1)
  expect_identical(chunk$nrow, 0L)
  expect_identical(chunk$columns, list(double(), character()))
  expect_true(duckdb_client_has_completed(stmt))

  duckdb_client_finalize(stmt)
  expect_error(duckdb_client_bind(stmt, list()), "finalized")
})

test_that("duckdb_client_bind() runs statements once per set of values", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  stmt <- duckdb_client_prepare(con, "INSERT INTO t VALUES (?)")
  duckdb_client_bind(stmt, list(list(type = "INTEGER", value = 1:3)))
  duckdb_client_execute(stmt)
  # The rows affected add up.
  expect_identical(duckdb_client_rows_affected(stmt), 3L)
  expect_true(duckdb_client_has_completed(stmt))

  # An empty batch does nothing.
  duckdb_client_bind(stmt, list(list(type = "INTEGER", value = integer())))
  duckdb_client_execute(stmt)
  expect_identical(duckdb_client_rows_affected(stmt), 0L)
  expect_identical(DBI::dbGetQuery(con$connection, "SELECT * FROM t")$a, 1:3)
  duckdb_client_finalize(stmt)
})

test_that("duckdb_client_param_value() turns server storage into R classes", {
  expect_identical(
    duckdb_client_param_value("DATE", 1),
    as.Date("1970-01-02")
  )
  expect_identical(
    duckdb_client_param_value("TIMESTAMP", 3600),
    as.POSIXct("1970-01-01 01:00:00", tz = "UTC")
  )
  # Times become text, written like DBI's literals, rounded to microseconds.
  expect_identical(
    duckdb_client_param_value("TIME", c(45296.5, 60, 1.25, 59.9999999, NA)),
    c("12:34:56.5", "00:01:00", "00:00:01.25", "00:01:00", NA)
  )
  # Signs and hours beyond 23 too, without the quotes.
  for (seconds in c(-1, -3601.5, 90000, 1e15)) {
    literal <- DBI::dbQuoteLiteral(
      DBI::ANSI(),
      as.difftime(seconds, units = "secs")
    )
    expect_identical(
      duckdb_client_param_value("TIME", seconds),
      gsub("'", "", literal@.Data)
    )
  }
  expect_error(
    duckdb_client_param_value("TIME", c(1, Inf)),
    "must be finite"
  )
  expect_identical(duckdb_client_param_value("VARCHAR", "x"), "x")
  skip_if_not_installed("bit64")
  expect_identical(
    duckdb_client_param_value("BIGINT", 1),
    bit64::as.integer64(1)
  )
  # An integer64 from glue_param() is bound as it is, exactly.
  big <- bit64::as.integer64("9007199254740993")
  expect_identical(duckdb_client_param_value("BIGINT", big), big)
})

test_that("dbBind() and params = on a duckdb connection match the Kazam engine", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT ? AS a, ? AS b")
  expect_identical(DBI::dbBind(res, list(1:2, c("x", "y"))), res)
  expect_identical(
    DBI::dbFetch(res),
    data.frame(a = 1:2, b = c("x", "y"))
  )
  expect_error(DBI::dbBind(res, list(1)), "2 placeholders")
  expect_error(DBI::dbBind(res, list(a = 1, b = 2)), "must not be named")
  DBI::dbClearResult(res)
  expect_error(DBI::dbBind(res, list(1, 2)), "cleared")

  # Values of each type come back as they were bound.
  skip_if_not_installed("blob")
  values <- list(
    TRUE,
    1.5,
    as.Date("2020-01-01"),
    as.POSIXct("2020-01-01 12:00:00", tz = "UTC"),
    as.difftime(3600, units = "secs"),
    blob::blob(as.raw(1:2))
  )
  rows <- DBI::dbGetQuery(
    con,
    "SELECT ? AS a, ? AS b, ? AS c, ? AS d, ? AS e, ? AS f",
    params = values
  )
  expect_identical(rows$a, TRUE)
  expect_identical(rows$b, 1.5)
  expect_identical(rows$c, as.Date("2020-01-01"))
  expect_equal(as.numeric(rows$d), as.numeric(values[[4]]))
  # A time stays text where nothing asks for a TIME,
  # see duckdb_client_param_value().
  expect_identical(rows$e, "01:00:00")
  expect_identical(unclass(rows$f)[[1]], as.raw(1:2))

  # A time can be inserted into a TIME column, see duckdb_client_param_value().
  DBI::dbExecute(con, "CREATE TEMPORARY TABLE times (a TIME)")
  DBI::dbExecute(con, "INSERT INTO times VALUES (?)", params = values[5])
  expect_equal(
    as.numeric(DBI::dbGetQuery(con, "SELECT * FROM times")$a),
    3600
  )

  DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_identical(
    DBI::dbExecute(con, "INSERT INTO t VALUES (?)", params = list(1:3)),
    3L
  )
  # A failing bind leaves no open result behind.
  expect_error(
    DBI::dbExecute(con, "INSERT INTO t VALUES (?)", params = list("x")),
    "x"
  )
  expect_identical(DBI::dbGetQuery(con, "SELECT * FROM t")$a, 1:3)

  # Arrow results share the glue.
  skip_if_not_installed("nanoarrow")
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a")
  expect_identical(DBI::dbBind(res, list(1:2)), res)
  DBI::dbClearResult(res)
})

test_that("dbBind() on a duckdb connection binds times wherever a TIME is expected", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  hour <- list(as.difftime(3600, units = "secs"))
  DBI::dbExecute(con, "CREATE TEMPORARY TABLE tt (a TIME, b INTEGER)")

  rows <- DBI::dbGetQuery(
    con,
    "INSERT INTO tt VALUES (?, 1) RETURNING a",
    params = hour
  )
  expect_equal(as.numeric(rows$a, units = "secs"), 3600)
  expect_identical(
    DBI::dbExecute(con, "INSERT INTO tt SELECT ?, 3", params = hour),
    1L
  )
  rows <- DBI::dbGetQuery(con, "SELECT CAST(? AS TIME) AS a", params = hour)
  expect_equal(as.numeric(rows$a, units = "secs"), 3600)
  rows <- DBI::dbGetQuery(
    con,
    "SELECT b FROM tt WHERE a = ? ORDER BY b",
    params = hour
  )
  expect_identical(rows$b, c(1L, 3L))
  # Compared with a time that DBI quoted, the text matches.
  rows <- DBI::dbGetQuery(
    con,
    paste0("SELECT ? = ", DBI::dbQuoteLiteral(con, hour[[1]]), " AS a"),
    params = hour
  )
  expect_true(rows$a)

  # Arithmetic needs a cast, see duckdb_client_param_value().
  expect_error(
    DBI::dbGetQuery(con, "SELECT ? + INTERVAL 1 HOUR AS a", params = hour)
  )
  rows <- DBI::dbGetQuery(
    con,
    paste(
      "SELECT CAST(? AS TIME) + INTERVAL 1 HOUR AS a,",
      "epoch(CAST(? AS TIME)) AS b"
    ),
    params = c(hour, hour)
  )
  expect_equal(as.numeric(rows$a, units = "secs"), 7200)
  expect_equal(rows$b, 3600)
  rows <- DBI::dbGetQuery(
    con,
    "SELECT a + CAST(? AS INTERVAL) AS a FROM tt WHERE b = 1",
    params = hour
  )
  expect_equal(as.numeric(rows$a, units = "secs"), 7200)
})

test_that("duckdb_client_tables() lists the tables and views that bare names find", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  expect_identical(duckdb_client_tables(con), character())

  DBI::dbExecute(con$connection, "CREATE TABLE \"My Table\" (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE b (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TEMPORARY TABLE t (a INTEGER)")
  # Views are listed, temporary ones with the temporary tables.
  DBI::dbExecute(con$connection, "CREATE VIEW v AS SELECT 1 AS a")
  DBI::dbExecute(con$connection, "CREATE TEMPORARY VIEW tv AS SELECT 1 AS a")
  # Neither the tables of other schemas nor of other attached databases are.
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.y (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE s.b (a INTEGER)")
  DBI::dbExecute(con$connection, "ATTACH ':memory:' AS other")
  DBI::dbExecute(con$connection, "CREATE TABLE other.o (a INTEGER)")
  # Temporary objects first, each scope sorted by sort() like the Kazam
  # server's ls(), whose order depends on the locale (R CMD check uses C).
  expect_identical(
    duckdb_client_tables(con),
    c("t", "tv", sort(c("b", "My Table", "v")))
  )

  # A temporary table hides the table of the same name.
  DBI::dbExecute(con$connection, "CREATE TEMPORARY TABLE B (a INTEGER)")
  expect_identical(
    duckdb_client_tables(con),
    c(sort(c("B", "t", "tv")), sort(c("My Table", "v")))
  )

  duckdb_client_disconnect(con)
  expect_error(duckdb_client_tables(con), "closed")
})

test_that("duckdb_client_tables() follows the search path", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE TABLE b (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.y (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE s.b (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE SCHEMA u")
  DBI::dbExecute(con$connection, "CREATE TABLE u.z (a INTEGER)")
  expect_identical(duckdb_client_tables(con), "b")

  # The tables of the main schema stay visible after `SET schema`,
  # and every listed name finds a table.
  for (setting in c("SET schema = 's'", "SET search_path = 's,main'")) {
    DBI::dbExecute(con$connection, setting)
    tables <- duckdb_client_tables(con)
    expect_identical(tables, sort(c("b", "y")))
    for (name in tables) {
      sql <- paste(
        "SELECT * FROM",
        DBI::dbQuoteIdentifier(con$connection, name)
      )
      expect_no_error(DBI::dbGetQuery(con$connection, sql))
    }
  }
})

test_that("duckdb_client_tables() folds ASCII case only, in every locale", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  # duckdb treats "\u00c9" and "\u00e9" as two tables, "Ab" and "aB" as one.
  DBI::dbExecute(con$connection, "CREATE TABLE \"\u00c9\" (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE \"\u00e9\" (b INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE \"Ab\" (c INTEGER)")
  expect_error(
    DBI::dbExecute(con$connection, "CREATE TABLE \"aB\" (d INTEGER)"),
    "already exists"
  )
  expect_identical(duckdb_client_fold_case("\u00c9Ab"), "\u00c9ab")
  for (locale in c("C", "C.UTF-8")) {
    old <- Sys.getlocale("LC_CTYPE")
    ok <- suppressWarnings(Sys.setlocale("LC_CTYPE", locale)) != ""
    if (ok) {
      expect_setequal(duckdb_client_tables(con), c("\u00c9", "\u00e9", "Ab"))
      expect_true(duckdb_client_table_exists(con, "\u00c9"))
      expect_true(duckdb_client_table_exists(con, "\u00e9"))
      expect_true(duckdb_client_table_exists(con, "AB"))
    }
    Sys.setlocale("LC_CTYPE", old)
  }
  DBI::dbExecute(con$connection, "DROP TABLE \"\u00c9\"")
  expect_false(duckdb_client_table_exists(con, "\u00c9"))
  expect_true(duckdb_client_table_exists(con, "\u00e9"))
})

test_that("dbListTables() on a duckdb connection matches the Kazam engine", {
  skip_if_not_installed("duckdb")
  tables <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    expect_identical(DBI::dbListTables(con), character())
    DBI::dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
    DBI::dbExecute(con, "CREATE TABLE b (a INTEGER)")
    DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
    tables[[engine]] <- DBI::dbListTables(con)
    expect_identical(tables[[engine]], c("t", sort(c("b", "My Table"))))
    DBI::dbDisconnect(con)
    expect_error(DBI::dbListTables(con), "closed")
  }
  # The same order for both engines, whatever the locale.
  expect_identical(tables$duckdb, tables$kazam)
})

test_that("duckdb_client_table_exists() finds temporary and own tables", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  expect_false(duckdb_client_table_exists(con, "My Table"))

  DBI::dbExecute(con$connection, "CREATE TABLE \"My Table\" (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TEMPORARY TABLE t (a INTEGER)")
  # Views count, as for dbListTables(); the tables of other schemas
  # and other attached databases do not, as a bare name does not find them.
  DBI::dbExecute(con$connection, "CREATE VIEW v AS SELECT 1 AS a")
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.st (a INTEGER)")
  DBI::dbExecute(con$connection, "ATTACH ':memory:' AS other")
  DBI::dbExecute(con$connection, "CREATE TABLE other.o (a INTEGER)")
  expect_true(duckdb_client_table_exists(con, "My Table"))
  expect_true(duckdb_client_table_exists(con, "t"))
  expect_true(duckdb_client_table_exists(con, "v"))
  expect_false(duckdb_client_table_exists(con, "st"))
  expect_false(duckdb_client_table_exists(con, "o"))
  # A schema on the search path makes its tables reachable by bare name.
  DBI::dbExecute(con$connection, "SET search_path = 's,main'")
  expect_true(duckdb_client_table_exists(con, "st"))
  expect_true(duckdb_client_table_exists(con, "My Table"))
  DBI::dbExecute(con$connection, "RESET search_path")

  # Names are matched regardless of case, as in the Kazam server,
  # and are plain names: quotes or dots are part of the name.
  expect_true(duckdb_client_table_exists(con, "my table"))
  expect_true(duckdb_client_table_exists(con, "T"))
  expect_false(duckdb_client_table_exists(con, "\"t\""))
  expect_false(duckdb_client_table_exists(con, "main.t"))

  expect_error(duckdb_client_table_exists(con, NA_character_), "single string")
  expect_error(duckdb_client_table_exists(con, c("a", "b")), "single string")

  duckdb_client_disconnect(con)
  expect_error(duckdb_client_table_exists(con, "t"), "closed")
})

test_that("dbExistsTable() on a duckdb connection matches the Kazam engine", {
  skip_if_not_installed("duckdb")
  # Every connection is closed at the end, also if an expectation fails.
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    },
    add = TRUE
  )
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons[[engine]] <- con
    expect_false(DBI::dbExistsTable(con, "My Table"))
    DBI::dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
    DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
    expect_true(DBI::dbExistsTable(con, "My Table"))
    expect_true(DBI::dbExistsTable(
      con,
      DBI::dbQuoteIdentifier(con, "My Table")
    ))
    expect_true(DBI::dbExistsTable(con, DBI::Id(table = "t")))
    expect_true(DBI::dbExistsTable(con, "MY TABLE"))
    expect_error(DBI::dbExistsTable(con, ""), "must not be empty")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbExistsTable(con, "t"), "closed")
  }
})

test_that("duckdb_client_drop_table() drops the table that the name finds", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(
    con$connection,
    "CREATE TABLE \"with \"\"quotes\"\"\" (a INTEGER)"
  )
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TEMPORARY TABLE t (b INTEGER)")
  DBI::dbExecute(con$connection, "CREATE VIEW v AS SELECT 1 AS a")

  # The name is quoted by duckdb, quotes inside included.
  duckdb_client_drop_table(con, "with \"quotes\"")
  expect_false(duckdb_client_table_exists(con, "with \"quotes\""))

  # A bare name finds the temporary table first, regardless of case,
  # as in duckdb_client_tables() and in the Kazam server.
  duckdb_client_drop_table(con, "T")
  expect_true(duckdb_client_table_exists(con, "t"))
  expect_identical(
    names(DBI::dbGetQuery(con$connection, "SELECT * FROM t")),
    "a"
  )

  # temporary = TRUE never reaches the table of the current database.
  expect_error(
    duckdb_client_drop_table(con, "t", temporary = TRUE),
    "does not exist"
  )
  duckdb_client_drop_table(con, "t", temporary = TRUE, fail_if_missing = FALSE)
  expect_true(duckdb_client_table_exists(con, "t"))

  duckdb_client_drop_table(con, "t")
  expect_false(duckdb_client_table_exists(con, "t"))
  expect_error(duckdb_client_drop_table(con, "t"), "does not exist")
  duckdb_client_drop_table(con, "t", fail_if_missing = FALSE)

  # A view exists, but is not a table to drop.
  expect_error(duckdb_client_drop_table(con, "v"), "View")
  expect_true(duckdb_client_table_exists(con, "v"))

  expect_error(duckdb_client_drop_table(con, NA_character_), "single string")
  expect_error(duckdb_client_drop_table(con, c("a", "b")), "single string")

  duckdb_client_disconnect(con)
  expect_error(duckdb_client_drop_table(con, "t"), "closed")
})

test_that("duckdb_client_drop_table() follows the search path", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.st (a INTEGER)")
  # Off the search path, the name does not find the table,
  # which duckdb_client_table_exists() agrees with.
  expect_false(duckdb_client_table_exists(con, "st"))
  expect_error(duckdb_client_drop_table(con, "st"), "does not exist")
  DBI::dbExecute(con$connection, "SET search_path = 's,main'")
  expect_true(duckdb_client_table_exists(con, "st"))
  duckdb_client_drop_table(con, "ST")
  expect_false(duckdb_client_table_exists(con, "st"))
})

test_that("dbRemoveTable() on a duckdb connection matches the Kazam engine", {
  skip_if_not_installed("duckdb")
  # Every connection is closed at the end, also if an expectation fails.
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    },
    add = TRUE
  )
  tables <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons[[engine]] <- con
    DBI::dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
    DBI::dbExecute(con, "CREATE TABLE b (a INTEGER)")
    DBI::dbExecute(con, "CREATE TABLE t (a INTEGER)")
    DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
    expect_true(DBI::dbRemoveTable(con, "t", temporary = TRUE))
    expect_error(DBI::dbRemoveTable(con, "t", temporary = TRUE))
    expect_invisible(DBI::dbRemoveTable(
      con,
      "t",
      temporary = TRUE,
      fail_if_missing = FALSE
    ))
    tables[[engine]] <- DBI::dbListTables(con)
    expect_identical(tables[[engine]], sort(c("b", "My Table", "t")))
    expect_true(DBI::dbRemoveTable(
      con,
      DBI::dbQuoteIdentifier(con, "My Table")
    ))
    expect_true(DBI::dbRemoveTable(con, DBI::Id(table = "T")))
    expect_identical(DBI::dbListTables(con), "b")
    expect_error(DBI::dbRemoveTable(con, ""), "must not be empty")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbRemoveTable(con, "b"), "closed")
  }
  # The same order for both engines, whatever the locale.
  expect_identical(tables$duckdb, tables$kazam)
})

test_that("duckdb_client_table_columns() describes the table that the name finds", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(
    con$connection,
    "CREATE TABLE \"My Table\" (b INTEGER, \"A b\" VARCHAR, i INTERVAL)"
  )
  DBI::dbExecute(
    con$connection,
    "INSERT INTO \"My Table\" VALUES (1, 'x', NULL)"
  )
  DBI::dbExecute(con$connection, "CREATE VIEW v AS SELECT 1 AS q, 'a' AS p")
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.st (y INTEGER, x INTEGER)")

  # The table's column order, with duckdb's type names,
  # also for types that the client cannot fetch.
  expect_identical(
    duckdb_client_table_columns(con, "My Table"),
    list(
      names = c("b", "A b", "i"),
      types = c("INTEGER", "VARCHAR", "INTERVAL")
    )
  )
  # Names are matched regardless of case; views are described like tables.
  expect_identical(
    duckdb_client_table_columns(con, "my table")$names,
    c("b", "A b", "i")
  )
  expect_identical(duckdb_client_table_columns(con, "V")$names, c("q", "p"))

  # A temporary table hides the table of the same name, regardless of case,
  # as in duckdb_client_tables() and in the Kazam server.
  DBI::dbExecute(
    con$connection,
    "CREATE TEMPORARY TABLE \"MY TABLE\" (z INTEGER)"
  )
  expect_identical(duckdb_client_table_columns(con, "My Table")$names, "z")

  # Tables of schemas off the search path are not found by a bare name,
  # as duckdb_client_table_exists() agrees.
  expect_false(duckdb_client_table_exists(con, "st"))
  expect_error(duckdb_client_table_columns(con, "st"), "not found")
  DBI::dbExecute(con$connection, "SET search_path = 's,main'")
  expect_true(duckdb_client_table_exists(con, "st"))
  expect_identical(duckdb_client_table_columns(con, "ST")$names, c("y", "x"))
  DBI::dbExecute(con$connection, "RESET search_path")

  # Names are plain names: quotes or dots are part of the name.
  expect_error(duckdb_client_table_columns(con, "s.st"), "not found")
  expect_error(duckdb_client_table_columns(con, "missing"), "not found")
  expect_error(duckdb_client_table_columns(con, NA_character_), "single string")
  expect_error(duckdb_client_table_columns(con, c("a", "b")), "single string")

  duckdb_client_disconnect(con)
  expect_error(duckdb_client_table_columns(con, "v"), "closed")
})

test_that("duckdb_client_table_columns() follows the order of the search path", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE t (m INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE s.T (s INTEGER)")
  # The first schema on the search path that has the table wins,
  # as for the statements that duckdb runs.
  for (path in c("s,main", "main,s")) {
    DBI::dbExecute(con$connection, paste0("SET search_path = '", path, "'"))
    expect_identical(
      duckdb_client_table_columns(con, "t")$names,
      names(DBI::dbGetQuery(con$connection, "SELECT * FROM t"))
    )
  }
  DBI::dbExecute(con$connection, "SET search_path = 's,main'")
  expect_identical(duckdb_client_table_columns(con, "t")$names, "s")
})

test_that("duckdb_client_table_columns() ignores the default sort order settings", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(
    con$connection,
    "CREATE TABLE t (a INTEGER, b INTEGER, c INTEGER)"
  )
  DBI::dbExecute(con$connection, "CREATE TABLE s.t (x INTEGER)")
  DBI::dbExecute(con$connection, "SET default_order = 'desc'")
  DBI::dbExecute(con$connection, "SET default_null_order = 'nulls_first'")
  expect_identical(
    duckdb_client_table_columns(con, "t")$names,
    c("a", "b", "c")
  )
  # With only s on the search path, main is searched after it.
  DBI::dbExecute(con$connection, "SET search_path = 's'")
  expect_identical(
    duckdb_client_table_columns(con, "t")$names,
    names(DBI::dbGetQuery(con$connection, "SELECT * FROM t"))
  )
  expect_identical(duckdb_client_table_columns(con, "T")$names, "x")
})

test_that("duckdb_client_table_columns() folds ASCII case only", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  # duckdb treats "\u00c9" and "\u00e9" as two tables.
  DBI::dbExecute(con$connection, "CREATE TABLE \"\u00c9a\" (upper INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE \"\u00e9a\" (lower INTEGER)")
  expect_identical(duckdb_client_table_columns(con, "\u00c9A")$names, "upper")
  expect_identical(duckdb_client_table_columns(con, "\u00e9A")$names, "lower")
  DBI::dbExecute(con$connection, "DROP TABLE \"\u00c9a\"")
  expect_error(duckdb_client_table_columns(con, "\u00c9a"), "not found")
  # A collation set by the user does not change how names match.
  DBI::dbExecute(con$connection, "SET default_collation = 'nocase'")
  expect_error(duckdb_client_table_columns(con, "\u00c9a"), "not found")
  expect_identical(duckdb_client_table_columns(con, "\u00e9A")$names, "lower")
})

test_that("duckdb catalog verbs match schema names regardless of ASCII case only", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE SCHEMA s")
  DBI::dbExecute(con$connection, "CREATE TABLE s.u (x INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE t (m INTEGER)")
  DBI::dbExecute(con$connection, "CREATE TABLE s.t (s INTEGER)")
  DBI::dbExecute(con$connection, "CREATE SCHEMA \"\u00c9\"")
  DBI::dbExecute(con$connection, "CREATE TABLE \"\u00c9\".w (e INTEGER)")
  # duckdb's own resolution is the reference: "S" searches the schema "s".
  DBI::dbExecute(con$connection, "SET search_path = 'S'")
  for (table in c("u", "t")) {
    expect_identical(
      duckdb_client_table_columns(con, table)$names,
      names(DBI::dbGetQuery(con$connection, paste("SELECT * FROM", table)))
    )
  }
  expect_identical(duckdb_client_table_columns(con, "t")$names, "s")
  expect_true(duckdb_client_table_exists(con, "u"))
  expect_setequal(duckdb_client_tables(con), c("t", "u"))
  # A non-ASCII schema name is not folded, also with a case-insensitive
  # default collation.
  DBI::dbExecute(con$connection, "CREATE SCHEMA \"\u00e9\"")
  DBI::dbExecute(con$connection, "SET default_collation = 'nocase'")
  DBI::dbExecute(con$connection, "SET search_path = '\u00e9'")
  expect_error(
    DBI::dbGetQuery(con$connection, "SELECT * FROM w"),
    "does not exist"
  )
  expect_false(duckdb_client_table_exists(con, "w"))
  expect_error(duckdb_client_table_columns(con, "w"), "not found")
  DBI::dbExecute(con$connection, "SET search_path = '\u00c9'")
  expect_true(duckdb_client_table_exists(con, "w"))
  expect_identical(duckdb_client_table_columns(con, "W")$names, "e")
})

test_that("duckdb_client_table_columns() only describes tables and views", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  # A file name that duckdb would read in a query is not a table,
  # neither is a URL, a system view, or a table function:
  # the client never sends the name to duckdb as SQL.
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines(c("a,b", "1,2"), "data.csv")
  expect_identical(
    names(DBI::dbGetQuery(con$connection, "SELECT * FROM \"data.csv\"")),
    c("a", "b")
  )
  expect_error(duckdb_client_table_columns(con, "data.csv"), "not found")
  expect_error(
    duckdb_client_table_columns(con, "https://example.com/data.parquet"),
    "not found"
  )
  expect_error(duckdb_client_table_columns(con, "pg_class"), "not found")
  expect_error(duckdb_client_table_columns(con, "duckdb_tables"), "not found")
  # These names do not exist for dbExistsTable() either.
  expect_false(duckdb_client_table_exists(con, "data.csv"))
  expect_false(duckdb_client_table_exists(con, "pg_class"))

  # A view keeps the columns recorded when it was created,
  # even after its base table is gone.
  DBI::dbExecute(con$connection, "CREATE TABLE base (a INTEGER)")
  DBI::dbExecute(con$connection, "CREATE VIEW v AS SELECT a FROM base")
  DBI::dbExecute(con$connection, "DROP TABLE base")
  expect_identical(duckdb_client_table_columns(con, "v")$names, "a")
})

test_that("dbListFields() on a duckdb connection matches the Kazam engine", {
  skip_if_not_installed("duckdb")
  # Every connection is closed at the end, also if an expectation fails.
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    },
    add = TRUE
  )
  fields <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons[[engine]] <- con
    DBI::dbExecute(
      con,
      "CREATE TABLE \"My Table\" (b INTEGER, \"A b\" VARCHAR)"
    )
    DBI::dbExecute(con, "CREATE TABLE t (a INTEGER)")
    DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (c INTEGER, a INTEGER)")
    fields[[engine]] <- list(
      DBI::dbListFields(con, "My Table"),
      DBI::dbListFields(con, DBI::dbQuoteIdentifier(con, "My Table")),
      DBI::dbListFields(con, DBI::Id(table = "MY TABLE")),
      DBI::dbListFields(con, "T")
    )
    # The table's column order, not sorted; the temporary table first.
    expect_identical(
      fields[[engine]],
      list(c("b", "A b"), c("b", "A b"), c("b", "A b"), c("c", "a"))
    )
    expect_error(DBI::dbListFields(con, "missing"), "not found")
    expect_error(DBI::dbListFields(con, c("a", "b")), "single")
    expect_error(DBI::dbListFields(con, ""), "must not be empty")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbListFields(con, "t"), "closed")
  }
  expect_identical(fields$duckdb, fields$kazam)
})

test_that("dbListObjects() on a duckdb connection matches the Kazam engine", {
  skip_if_not_installed("duckdb")
  # Every connection is closed at the end, also if an expectation fails.
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    },
    add = TRUE
  )
  objects <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons[[engine]] <- con
    expect_identical(nrow(DBI::dbListObjects(con)), 0L)
    DBI::dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
    DBI::dbExecute(con, "CREATE TABLE b (a INTEGER)")
    DBI::dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
    objects[[engine]] <- DBI::dbListObjects(con)
    expect_identical(names(objects[[engine]]), c("table", "is_prefix"))
    # The tables of dbListTables(), in its order, each as an Id with
    # only a table component; no schemas, so no prefixes.
    expect_identical(
      objects[[engine]]$table,
      I(lapply(c("t", sort(c("b", "My Table"))), function(x) {
        DBI::Id(table = x)
      }))
    )
    expect_identical(objects[[engine]]$is_prefix, rep(FALSE, 3))
    # Nothing lies below a prefix, as no schemas are exposed.
    expect_identical(nrow(DBI::dbListObjects(con, prefix = "main")), 0L)
    expect_identical(
      nrow(DBI::dbListObjects(con, prefix = DBI::Id(schema = "main"))),
      0L
    )
    expect_error(DBI::dbListObjects(con, prefix = 1), "SQL, Id, or character")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbListObjects(con), "closed")
    expect_error(DBI::dbListObjects(con, prefix = "main"), "closed")
  }
  expect_identical(objects$duckdb, objects$kazam)
})

test_that("dbListObjects() on a duckdb connection lists what dbListTables() lists", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE a (x INTEGER)")
  # Views count; the tables of another schema do not,
  # as dbListTables() does not list them.
  DBI::dbExecute(con, "CREATE VIEW v AS SELECT 1 AS x")
  DBI::dbExecute(con, "CREATE SCHEMA s")
  DBI::dbExecute(con, "CREATE TABLE s.st (x INTEGER)")
  objects <- DBI::dbListObjects(con)
  expect_identical(
    vapply(objects$table, function(x) x@name[["table"]], character(1)),
    DBI::dbListTables(con)
  )
  expect_identical(DBI::dbListTables(con), sort(c("a", "v")))
  expect_false(any(objects$is_prefix))
})

test_that("duckdb_client_begin() starts a transaction and refuses a nested one", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(duckdb_client_begin(con), con)
  expect_true(duckdb_client_in_transaction(con))
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  # A nested BEGIN is refused without aborting the active transaction,
  # whose changes can still be committed.
  expect_error(duckdb_client_begin(con), "A transaction is already active.")
  DBI::dbExecute(con$connection, "INSERT INTO t VALUES (1)")
  DBI::dbExecute(con$connection, "COMMIT")
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(DBI::dbGetQuery(con$connection, "SELECT a FROM t")$a, 1L)
  duckdb_client_disconnect(con)
  expect_error(duckdb_client_begin(con), "The connection is closed.")
})

test_that("dbBegin() works the same for both engines", {
  skip_if_not_installed("duckdb")
  dbname <- "kazam-test-dbBegin-engines"
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    }
  )
  seen <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    other <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    cons <- c(cons, con, other)
    DBI::dbWriteTable(other, "b", data.frame(a = 0L))
    begun <- withVisible(DBI::dbBegin(con))
    expect_identical(begun, list(value = TRUE, visible = FALSE))
    DBI::dbWriteTable(con, "My Table", data.frame(a = 1L))
    expect_error(DBI::dbBegin(con), "A transaction is already active.")
    # The nested dbBegin() left the transaction intact.
    DBI::dbAppendTable(con, "b", data.frame(a = 1L))
    expect_identical(DBI::dbListTables(con), sort(c("b", "My Table")))
    expect_identical(DBI::dbListTables(other), "b")
    # Closing the connection discards the transaction.
    DBI::dbDisconnect(con)
    expect_error(DBI::dbBegin(con), "closed")
    seen[[engine]] <- list(
      tables = DBI::dbListTables(other),
      b = DBI::dbReadTable(other, "b")
    )
    DBI::dbRemoveTable(other, "b")
    DBI::dbDisconnect(other)
  }
  expect_identical(seen$kazam, list(tables = "b", b = data.frame(a = 0L)))
  expect_identical(seen$duckdb, seen$kazam)
})

test_that("duckdb_client_commit() ends the transaction and needs one", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  # Without a transaction, the error is the Kazam server's, not duckdb's.
  expect_error(duckdb_client_commit(con), "No transaction is active.")
  duckdb_client_begin(con)
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  expect_identical(duckdb_client_commit(con), con)
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(DBI::dbListTables(con$connection), "t")
  expect_error(duckdb_client_commit(con), "No transaction is active.")
  # An aborted transaction is not silently rolled back by a COMMIT:
  # the error stays until the transaction is rolled back.
  duckdb_client_begin(con)
  DBI::dbExecute(con$connection, "INSERT INTO t VALUES (1)")
  expect_error(DBI::dbExecute(con$connection, "SELECT * FROM nope"))
  expect_error(duckdb_client_commit(con), "aborted")
  duckdb_client_rollback(con)
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(
    DBI::dbGetQuery(con$connection, "SELECT a FROM t")$a,
    integer()
  )
  duckdb_client_disconnect(con)
  expect_error(duckdb_client_commit(con), "The connection is closed.")
})

test_that("dbCommit() works the same for both engines", {
  skip_if_not_installed("duckdb")
  dbname <- "kazam-test-dbCommit-engines"
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    }
  )
  seen <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    other <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    cons <- c(cons, con, other)
    expect_error(DBI::dbCommit(con), "No transaction is active.")
    DBI::dbBegin(con)
    DBI::dbWriteTable(con, "My Table", data.frame(a = 1L))
    DBI::dbWriteTable(con, "b", data.frame(a = 2L))
    expect_identical(DBI::dbListTables(other), character())
    committed <- withVisible(DBI::dbCommit(con))
    expect_identical(committed, list(value = TRUE, visible = FALSE))
    expect_error(DBI::dbCommit(con), "No transaction is active.")
    # dbWithTransaction() from DBI commits through dbCommit().
    DBI::dbWithTransaction(
      con,
      DBI::dbAppendTable(con, "b", data.frame(a = 3L))
    )
    seen[[engine]] <- list(
      tables = DBI::dbListTables(other),
      b = DBI::dbReadTable(other, "b")
    )
    DBI::dbRemoveTable(other, "My Table")
    DBI::dbRemoveTable(other, "b")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbCommit(con), "closed")
    DBI::dbDisconnect(other)
  }
  expect_identical(
    seen$kazam,
    list(tables = sort(c("b", "My Table")), b = data.frame(a = 2:3))
  )
  expect_identical(seen$duckdb, seen$kazam)
})

test_that("dbCommit() refuses a transaction aborted by an error on duckdb", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "t", data.frame(a = 1L))
  DBI::dbBegin(con)
  DBI::dbAppendTable(con, "t", data.frame(a = 2L))
  expect_error(DBI::dbGetQuery(con, "SELECT * FROM nope"))
  # duckdb has aborted the transaction: a COMMIT would silently roll it back,
  # so dbCommit() and dbBegin() raise duckdb's error instead.
  expect_error(DBI::dbCommit(con), "aborted")
  expect_error(DBI::dbBegin(con), "aborted")
  # dbRollback() ends the aborted transaction.
  DBI::dbRollback(con)
  expect_identical(DBI::dbReadTable(con, "t"), data.frame(a = 1L))
  expect_error(DBI::dbCommit(con), "No transaction is active.")
})

test_that("duckdb_client_rollback() discards the transaction and needs one", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  DBI::dbExecute(con$connection, "CREATE TABLE t (a INTEGER)")
  # Without a transaction, the error is the Kazam server's, not duckdb's.
  expect_error(duckdb_client_rollback(con), "No transaction is active.")
  duckdb_client_begin(con)
  DBI::dbExecute(con$connection, "INSERT INTO t VALUES (1)")
  expect_identical(duckdb_client_rollback(con), con)
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(
    DBI::dbGetQuery(con$connection, "SELECT a FROM t")$a,
    integer()
  )
  expect_error(duckdb_client_rollback(con), "No transaction is active.")
  # A transaction aborted by an error can still be rolled back,
  # which leaves no transaction behind.
  duckdb_client_begin(con)
  DBI::dbExecute(con$connection, "INSERT INTO t VALUES (2)")
  expect_error(DBI::dbExecute(con$connection, "SELECT * FROM nope"))
  expect_error(duckdb_client_in_transaction(con), "aborted")
  expect_identical(duckdb_client_rollback(con), con)
  expect_false(duckdb_client_in_transaction(con))
  expect_identical(
    DBI::dbGetQuery(con$connection, "SELECT a FROM t")$a,
    integer()
  )
  expect_error(duckdb_client_rollback(con), "No transaction is active.")
  duckdb_client_disconnect(con)
  expect_error(duckdb_client_rollback(con), "The connection is closed.")
})

test_that("duckdb_client_rollback() passes on errors other than an aborted transaction", {
  skip_if_not_installed("duckdb")
  con <- duckdb_client_connect(":memory:")
  on.exit(duckdb_client_disconnect(con))
  duckdb_client_begin(con)
  local_mocked_bindings(
    duckdb_client_in_transaction = function(con) stop("Connection lost.")
  )
  expect_error(duckdb_client_rollback(con), "Connection lost.")
  # The error came before the ROLLBACK: the transaction is still active.
  local_mocked_bindings(
    duckdb_client_in_transaction = function(con) TRUE
  )
  expect_identical(duckdb_client_rollback(con), con)
})

test_that("dbRollback() works the same for both engines", {
  skip_if_not_installed("duckdb")
  dbname <- "kazam-test-dbRollback-engines"
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    }
  )
  seen <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    other <- DBI::dbConnect(Kazam(), dbname = dbname, engine = engine)
    cons <- c(cons, con, other)
    DBI::dbWriteTable(other, "b", data.frame(a = 1L))
    expect_error(DBI::dbRollback(con), "No transaction is active.")
    DBI::dbBegin(con)
    DBI::dbWriteTable(con, "My Table", data.frame(a = 2L))
    DBI::dbAppendTable(con, "b", data.frame(a = 2L))
    rolled_back <- withVisible(DBI::dbRollback(con))
    expect_identical(rolled_back, list(value = TRUE, visible = FALSE))
    expect_error(DBI::dbRollback(con), "No transaction is active.")
    # dbWithTransaction() from DBI rolls back through dbRollback() on error.
    expect_error(
      DBI::dbWithTransaction(con, {
        DBI::dbAppendTable(con, "b", data.frame(a = 3L))
        stop("oops")
      }),
      "oops"
    )
    seen[[engine]] <- list(
      tables = DBI::dbListTables(con),
      b = DBI::dbReadTable(con, "b")
    )
    DBI::dbRemoveTable(other, "b")
    DBI::dbDisconnect(con)
    expect_error(DBI::dbRollback(con), "closed")
    DBI::dbDisconnect(other)
  }
  expect_identical(seen$kazam, list(tables = "b", b = data.frame(a = 1L)))
  expect_identical(seen$duckdb, seen$kazam)
})

test_that("dbWithTransaction() rolls back on duckdb, also an aborted transaction", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "t", data.frame(a = 1L))
  # An error in the code rolls the transaction back.
  expect_error(
    DBI::dbWithTransaction(con, {
      DBI::dbAppendTable(con, "t", data.frame(a = 2L))
      stop("boom")
    }),
    "boom"
  )
  expect_error(DBI::dbCommit(con), "No transaction is active.")
  expect_identical(DBI::dbReadTable(con, "t"), data.frame(a = 1L))
  # A failed statement aborts the transaction in duckdb,
  # and dbRollback() ends it all the same.
  expect_error(
    DBI::dbWithTransaction(con, {
      DBI::dbAppendTable(con, "t", data.frame(a = 3L))
      DBI::dbGetQuery(con, "SELECT * FROM nope")
    })
  )
  expect_error(DBI::dbCommit(con), "No transaction is active.")
  expect_identical(DBI::dbReadTable(con, "t"), data.frame(a = 1L))
})

test_that("dbFetchArrow() gives the same Arrow schema and values for both engines", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  sql <- paste(
    "SELECT 1 AS i, 1.5 AS d, 'x' AS s, TRUE AS b,",
    "CAST('2020-01-01' AS DATE) AS dt, CAST('10:00:00.123456' AS TIME) AS tm,",
    "CAST('2020-01-01 10:00:00' AS TIMESTAMP) AS ts,",
    "CAST(X'0102' AS BLOB) AS bl, CAST(12345678901 AS BIGINT) AS bi"
  )
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    }
  )
  seen <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons <- c(cons, con)
    res <- DBI::dbSendQueryArrow(con, sql)
    stream <- DBI::dbFetchArrow(res)
    schema <- nanoarrow::infer_nanoarrow_schema(stream)
    # Nothing is left: a second fetch returns zero rows with the same schema.
    rest <- DBI::dbFetchArrow(res)
    expect_true(DBI::dbHasCompleted(res))
    expect_identical(DBI::dbGetRowCount(res), 1L)
    DBI::dbClearResult(res)
    rest_schema <- nanoarrow::infer_nanoarrow_schema(rest)
    seen[[engine]] <- list(
      formats = vapply(schema$children, function(x) x$format, character(1)),
      data = as.data.frame(stream),
      rest = dim(as.data.frame(rest)),
      rest_formats = vapply(
        rest_schema$children,
        function(x) x$format,
        character(1)
      )
    )
  }
  expect_identical(
    unname(seen$kazam$formats),
    c("i", "g", "u", "b", "tdD", "ttu", "tsu:UTC", "z", "l")
  )
  expect_identical(seen$kazam$rest, c(0L, 9L))
  expect_identical(seen$kazam$rest_formats, seen$kazam$formats)
  expect_identical(seen$duckdb, seen$kazam)
})

test_that("dbFetchArrow() keeps duckdb's 64-bit integers exact", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("bit64")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  # Beyond 2^53, a double could not hold these values, so no warning either.
  stream <- expect_silent(DBI::dbGetQueryArrow(
    con,
    paste(
      "SELECT CAST('9007199254740993' AS BIGINT) AS i",
      "UNION ALL SELECT CAST('-9223372036854775807' AS BIGINT)",
      "UNION ALL SELECT NULL"
    )
  ))
  out <- nanoarrow::convert_array_stream(
    stream,
    data.frame(i = bit64::integer64())
  )
  expect_identical(
    as.character(out$i),
    c("9007199254740993", "-9223372036854775807", NA)
  )
})

test_that("dbFetchArrow() on duckdb returns the Arrow schema for zero rows", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (b BLOB, i BIGINT)")
  stream <- DBI::dbGetQueryArrow(con, "SELECT * FROM t")
  formats <- vapply(
    nanoarrow::infer_nanoarrow_schema(stream)$children,
    function(x) x$format,
    character(1)
  )
  expect_identical(unname(formats), c("z", "l"))
  # Bound parameters go the same way as for dbFetch().
  res <- DBI::dbSendQueryArrow(con, "SELECT ? + 1 AS a", params = list(1L))
  expect_identical(as.data.frame(DBI::dbFetchArrow(res)), data.frame(a = 2L))
  DBI::dbClearResult(res)
  expect_error(DBI::dbFetchArrow(res), "cleared")
})

test_that("dbFetchArrowChunk() cuts the same chunks for both engines", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  cons <- list()
  on.exit(
    for (con in cons) {
      if (DBI::dbIsValid(con)) DBI::dbDisconnect(con)
    }
  )
  formats <- function(array) {
    schema <- nanoarrow::infer_nanoarrow_schema(array)
    unname(vapply(schema$children, function(x) x$format, character(1)))
  }
  # Fetches chunks until an empty one, recording what each looked like.
  chunks <- function(con, sql) {
    res <- DBI::dbSendQueryArrow(con, sql)
    on.exit(DBI::dbClearResult(res))
    out <- list()
    repeat {
      chunk <- DBI::dbFetchArrowChunk(res)
      out[[length(out) + 1]] <- list(
        rows = chunk$length,
        formats = formats(chunk),
        completed = DBI::dbHasCompleted(res),
        row_count = DBI::dbGetRowCount(res)
      )
      if (chunk$length == 0 || length(out) > 4) break
    }
    out
  }
  data <- data.frame(a = 1:2000, b = as.character(1:2000))
  seen <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    cons <- c(cons, con)
    DBI::dbWriteTable(con, "t", data)
    seen[[engine]] <- list(
      # Exactly two full chunks: complete after the second, then one empty.
      full = chunks(con, "SELECT a, b FROM t"),
      # A partial last chunk.
      partial = chunks(con, "SELECT a, b FROM t WHERE a <= 1500"),
      # No rows at all: one empty chunk that still has the schema.
      empty = chunks(con, "SELECT a, b FROM t WHERE a > 2000")
    )
  }
  rows <- function(x) vapply(x, `[[`, integer(1), "rows")
  expect_identical(rows(seen$kazam$full), c(1000L, 1000L, 0L))
  expect_identical(rows(seen$kazam$partial), c(1000L, 500L, 0L))
  expect_identical(rows(seen$kazam$empty), 0L)
  expect_identical(
    vapply(seen$kazam$full, `[[`, logical(1), "completed"),
    c(FALSE, TRUE, TRUE)
  )
  expect_identical(
    vapply(seen$kazam$partial, `[[`, integer(1), "row_count"),
    c(1000L, 1500L, 1500L)
  )
  # The schema stays the same from the first chunk to the empty last one.
  all_formats <- unlist(
    lapply(unlist(seen$kazam, recursive = FALSE), `[[`, "formats")
  )
  expect_identical(unique(all_formats), c("i", "u"))
  expect_identical(seen$duckdb, seen$kazam)
})

test_that("dbFetchArrow() of a statement returns no columns for both engines", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    on.exit(DBI::dbDisconnect(con))
    res <- DBI::dbSendQueryArrow(con, "CREATE TABLE t (a INTEGER)")
    # As for dbFetch(), fetching from a statement warns.
    expect_warning(stream <- DBI::dbFetchArrow(res), "statement")
    schema <- nanoarrow::infer_nanoarrow_schema(stream)
    expect_identical(schema$format, "+s")
    expect_length(schema$children, 0)
    expect_identical(dim(as.data.frame(stream)), c(0L, 0L))
    expect_true(DBI::dbHasCompleted(res))
    expect_identical(DBI::dbGetRowCount(res), 0L)
    DBI::dbClearResult(res)
    expect_true(DBI::dbExistsTable(con, "t"))
    DBI::dbDisconnect(con)
    on.exit()
  }
})

test_that("dbBindArrow() binds the same values for both engines", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("blob")
  values <- data.frame(
    l = c(TRUE, NA, FALSE),
    i = c(1L, NA, -2L),
    x = c(1.5, NA, -0.25),
    s = c("a", NA, "é"),
    d = as.Date(c("2020-01-01", NA, "1969-12-31")),
    ts = as.POSIXct(
      c("2020-01-01 12:34:56", NA, "1960-06-30 00:00:01"),
      tz = "UTC"
    ),
    b = blob::blob(as.raw(1:3), NULL, raw())
  )
  params <- structure(values, names = rep("", ncol(values)))
  batch <- function(rows) nanoarrow::as_nanoarrow_array(params[rows, ])
  sql <- "SELECT ? AS l, ? AS i, ? AS x, ? AS s, ? AS d, ? AS ts, ? AS b"
  out <- list()
  for (engine in c("kazam", "duckdb")) {
    con <- DBI::dbConnect(Kazam(), engine = engine)
    on.exit(DBI::dbDisconnect(con))
    res <- DBI::dbSendQueryArrow(con, sql)
    # Two batches of one stream, bound together, as one set of rows.
    stream <- nanoarrow::basic_array_stream(list(batch(1:2), batch(3)))
    expect_identical(DBI::dbBindArrow(res, stream), res)
    out[[engine]] <- as.data.frame(DBI::dbFetchArrow(res))
    expect_identical(DBI::dbGetRowCount(res), 3L)
    # Binding an empty stream gives an empty result with the same columns.
    DBI::dbBindArrow(res, nanoarrow::basic_array_stream(list(batch(0))))
    expect_identical(nrow(as.data.frame(DBI::dbFetchArrow(res))), 0L)
    named <- nanoarrow::as_nanoarrow_array_stream(values)
    expect_error(DBI::dbBindArrow(res, named), "must not be named")
    DBI::dbClearResult(res)
    DBI::dbDisconnect(con)
    on.exit()
  }
  expect_identical(out$duckdb, out$kazam)
  expect_identical(out$duckdb$s, values$s)
  expect_identical(as.numeric(out$duckdb$ts), as.numeric(values$ts))
  expect_identical(as.list(out$duckdb$b), list(as.raw(1:3), NULL, raw()))
})

test_that("dbBindArrow() and dbBind() keep 64-bit integers exact on duckdb", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("bit64")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  x <- bit64::as.integer64(c("9007199254740993", "-9223372036854775807", NA))
  expected <- c("9007199254740993", "-9223372036854775807", NA)
  # Beyond 2^53, a double could not hold these values, so no warning either.
  sql <- "SELECT CAST(? AS VARCHAR) AS a, ? AS b"
  res <- DBI::dbSendQueryArrow(con, sql)
  params <- structure(data.frame(x, x), names = c("", ""))
  expect_silent(DBI::dbBindArrow(
    res,
    nanoarrow::as_nanoarrow_array_stream(params)
  ))
  stream <- DBI::dbFetchArrow(res)
  expect_identical(
    nanoarrow::infer_nanoarrow_schema(stream)$children$b$format,
    "l"
  )
  out <- nanoarrow::convert_array_stream(
    stream,
    data.frame(a = character(), b = bit64::integer64())
  )
  expect_identical(out$a, expected)
  expect_identical(as.character(out$b), expected)
  DBI::dbClearResult(res)
  # dbBind() binds integer64 exactly as well, see glue_param().
  out <- expect_silent(DBI::dbGetQuery(
    con,
    "SELECT CAST(? AS VARCHAR) AS a",
    params = list(x)
  ))
  expect_identical(out$a, expected)
})

test_that("dbBindArrow() binds a time as text on duckdb, as dbBind() does", {
  skip_if_not_installed("duckdb")
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("hms")
  con <- DBI::dbConnect(Kazam(), engine = "duckdb")
  on.exit(DBI::dbDisconnect(con))
  times <- hms::as_hms(c(3661.5, NA))
  params <- structure(data.frame(times), names = "")
  stream <- function() nanoarrow::as_nanoarrow_array_stream(params)
  # Where nothing asks for a TIME, the value stays text,
  # see duckdb_client_param_value().
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS t")
  DBI::dbBindArrow(res, stream())
  expect_identical(as.data.frame(DBI::dbFetchArrow(res))$t, c("01:01:01.5", NA))
  DBI::dbClearResult(res)
  # duckdb casts the text wherever a TIME is expected.
  res <- DBI::dbSendQueryArrow(con, "SELECT CAST(? AS TIME) AS t")
  DBI::dbBindArrow(res, stream())
  expect_identical(
    as.numeric(as.data.frame(DBI::dbFetchArrow(res))$t),
    c(3661.5, NA)
  )
  DBI::dbClearResult(res)
  DBI::dbExecute(con, "CREATE TABLE t (a TIME)")
  DBI::dbAppendTableArrow(
    con,
    "t",
    nanoarrow::as_nanoarrow_array_stream(data.frame(a = times))
  )
  res <- DBI::dbSendQueryArrow(con, "SELECT COUNT(*) AS n FROM t WHERE a = ?")
  DBI::dbBindArrow(res, stream())
  expect_equal(as.data.frame(DBI::dbFetchArrow(res))$n, c(1, 0))
  DBI::dbClearResult(res)
})
