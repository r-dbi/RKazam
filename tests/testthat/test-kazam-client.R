test_that("the client reports its version as a string", {
  version <- kazam_client_version()
  expect_type(version, "character")
  expect_length(version, 1)
  expect_s3_class(package_version(version), "package_version")
})

test_that("the client lists the server's data types", {
  types <- kazam_client_types()
  expect_type(types, "character")
  expect_true(all(c("INTEGER", "DOUBLE", "VARCHAR", "BLOB") %in% types))
})

test_that("the client turns error replies into errors", {
  expect_error(kazam_client_request(NULL, list(op = "nonsense")), "nonsense")
})

test_that("connecting returns a handle to a server session", {
  con <- kazam_client_connect(":memory:")
  expect_s3_class(con, "kazam_connection")
  expect_identical(con$dbname, ":memory:")
  expect_type(con$session, "character")
  expect_false(identical(con$session, kazam_client_connect(":memory:")$session))
})

test_that("only the handle that the client opened is open", {
  con <- kazam_client_connect(":memory:")
  expect_true(kazam_client_is_open(con))
  expect_false(kazam_client_is_open(unserialize(serialize(con, NULL))))

  # The server no longer knows the session.
  rm(list = con$session, envir = kazam_server_sessions)
  expect_false(kazam_client_is_open(con))
})

test_that("disconnecting closes the session and releases the socket", {
  n <- length(kazam_client_sockets)
  con <- kazam_client_connect(":memory:")
  expect_length(kazam_client_sockets, n + 1)
  kazam_client_disconnect(con)
  expect_length(kazam_client_sockets, n)
  expect_false(kazam_client_is_open(con))
  expect_false(
    kazam_client_request(con$session, list(op = "session_status"))$open
  )
})

test_that("a copy of a handle does not close the connection", {
  con <- kazam_client_connect(":memory:")
  kazam_client_disconnect(unserialize(serialize(con, NULL)))
  expect_true(kazam_client_is_open(con))
  kazam_client_disconnect(con)
})

test_that("asking about a handle without a usable session id is not an error", {
  con <- structure(new.env(), class = "kazam_connection")
  for (session in list(NULL, "", NA_character_, c("a", "b"))) {
    con$session <- session
    expect_false(kazam_client_is_open(con))
    expect_silent(kazam_client_disconnect(con))
  }
})

test_that("the client asks the server for its version", {
  con <- kazam_client_connect(":memory:")
  expect_identical(kazam_client_server_version(con), kazam_server_version)
  kazam_client_disconnect(con)
})

test_that("the client remembers the name of the database", {
  con <- kazam_client_connect("test-client-dbname")
  on.exit(kazam_client_disconnect(con))
  expect_identical(kazam_client_dbname(con), "test-client-dbname")
})
test_that("the client prepares, executes, and finalizes statements", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a, 'x' AS b")
  expect_s3_class(stmt, "kazam_statement")
  expect_identical(kazam_client_n_params(stmt), 0L)
  expect_null(stmt$columns)

  kazam_client_execute(stmt)
  expect_identical(
    stmt$columns,
    list(names = c("a", "b"), types = c("INTEGER", "VARCHAR"))
  )

  kazam_client_finalize(stmt)
  expect_null(stmt$id)
  expect_silent(kazam_client_finalize(stmt))
  kazam_client_disconnect(con)
})

test_that("the client reports SQL errors and closed connections", {
  con <- kazam_client_connect(":memory:")
  expect_error(kazam_client_prepare(con, "SELLECT"), "SELLECT")
  stmt <- kazam_client_prepare(con, "SELECT ? AS a")
  expect_identical(kazam_client_n_params(stmt), 1L)
  expect_error(kazam_client_execute(stmt), "parameter")
  kazam_client_disconnect(con)

  expect_error(kazam_client_prepare(con, "SELECT 1"), "closed")
  # Finalizing after disconnecting is allowed.
  expect_silent(kazam_client_finalize(stmt))
})

test_that("the client fetches rows of an executed statement", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a, 'x' AS b")
  kazam_client_execute(stmt)
  chunk <- kazam_client_fetch(stmt, 0)
  expect_identical(chunk$names, c("a", "b"))
  expect_identical(chunk$types, c("INTEGER", "VARCHAR"))
  expect_identical(chunk$columns, list(integer(), character()))
  expect_identical(chunk$nrow, 0L)
  expect_false(stmt$completed)

  chunk <- kazam_client_fetch(stmt, -1)
  expect_identical(chunk$columns, list(1L, "x"))
  expect_true(stmt$completed)

  kazam_client_finalize(stmt)
  expect_error(kazam_client_fetch(stmt, -1), "finalized")
  kazam_client_disconnect(con)
})

test_that("a statement has completed once a fetch reaches the end", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a UNION ALL SELECT 2")
  kazam_client_execute(stmt)
  expect_false(kazam_client_has_completed(stmt))
  kazam_client_fetch(stmt, 2)
  expect_true(kazam_client_has_completed(stmt))

  kazam_client_finalize(stmt)
  expect_error(kazam_client_has_completed(stmt), "finalized")
  kazam_client_disconnect(con)
})

test_that("a statement is open until finalized or disconnected", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a")
  expect_true(kazam_client_statement_is_open(stmt))
  kazam_client_finalize(stmt)
  expect_false(kazam_client_statement_is_open(stmt))

  stmt <- kazam_client_prepare(con, "SELECT 1 AS a")
  kazam_client_disconnect(con)
  expect_false(kazam_client_statement_is_open(stmt))
})

test_that("a statement handle knows its SQL until finalized", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a")
  expect_identical(kazam_client_sql(stmt), "SELECT 1 AS a")
  kazam_client_finalize(stmt)
  expect_error(kazam_client_sql(stmt), "finalized")
})

test_that("the client describes the columns of an executed statement", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a, 'x' AS a, 1.5")
  kazam_client_execute(stmt)
  columns <- kazam_client_columns(stmt)
  expect_identical(columns$names, c("a", "a", "1.5"))
  expect_identical(columns$types, c("INTEGER", "VARCHAR", "DOUBLE"))

  kazam_client_finalize(stmt)
  expect_error(kazam_client_columns(stmt), "finalized")
  kazam_client_disconnect(con)
})

test_that("an unexecuted statement has no column description", {
  con <- kazam_client_connect(":memory:")
  stmt <- kazam_client_prepare(con, "SELECT ? AS a")
  expect_error(kazam_client_columns(stmt), "not been executed")
  kazam_client_finalize(stmt)
  kazam_client_disconnect(con)
})

test_that("a statement handle counts the rows fetched so far", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(
    con,
    "SELECT 1 AS a UNION ALL SELECT 2 UNION ALL SELECT 3"
  )
  kazam_client_execute(stmt)
  expect_identical(kazam_client_row_count(stmt), 0L)
  kazam_client_fetch(stmt, 2)
  expect_identical(kazam_client_row_count(stmt), 2L)
  kazam_client_fetch(stmt, -1)
  expect_identical(kazam_client_row_count(stmt), 3L)
  kazam_client_fetch(stmt, -1)
  expect_identical(kazam_client_row_count(stmt), 3L)
  kazam_client_finalize(stmt)
  expect_error(kazam_client_row_count(stmt), "finalized")
})

test_that("an executed statement is complete and reports the rows it affected", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "CREATE TABLE t AS SELECT 1 AS a")
  expect_identical(kazam_client_rows_affected(stmt), NA_integer_)
  expect_false(kazam_client_has_completed(stmt))
  kazam_client_execute(stmt)
  expect_true(kazam_client_has_completed(stmt))
  expect_identical(kazam_client_rows_affected(stmt), 1L)
  expect_identical(
    kazam_client_columns(stmt),
    list(names = character(), types = character())
  )
  expect_identical(kazam_client_row_count(stmt), 0L)
  kazam_client_finalize(stmt)
})

test_that("a query affects no rows, and a finalized statement cannot tell", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "SELECT 1 AS a")
  kazam_client_execute(stmt)
  expect_identical(kazam_client_rows_affected(stmt), 0L)
  kazam_client_finalize(stmt)
  expect_error(kazam_client_rows_affected(stmt), "finalized")
})

test_that("bound values are used by the next execution, which starts over", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "SELECT ? AS a")
  kazam_client_bind(stmt, list(list(type = "DOUBLE", value = c(1.5, 2.5))))
  expect_error(kazam_client_columns(stmt), "not been executed")
  kazam_client_execute(stmt)
  expect_identical(kazam_client_fetch(stmt, -1)$columns, list(c(1.5, 2.5)))
  expect_true(kazam_client_has_completed(stmt))
  expect_identical(kazam_client_row_count(stmt), 2L)

  kazam_client_bind(stmt, list(list(type = "DOUBLE", value = 3.5)))
  expect_false(kazam_client_has_completed(stmt))
  expect_identical(kazam_client_row_count(stmt), 0L)
  kazam_client_execute(stmt)
  expect_false(kazam_client_has_completed(stmt))
  expect_identical(kazam_client_row_count(stmt), 0L)
  expect_identical(kazam_client_fetch(stmt, -1)$columns, list(3.5))

  expect_error(
    kazam_client_bind(stmt, list(list(type = "DOUBLE", value = 1:2), NULL)),
    "needs 1 values"
  )
  kazam_client_finalize(stmt)
  expect_error(kazam_client_bind(stmt, list()), "finalized")
  expect_error(kazam_client_execute(stmt), "finalized")
})

test_that("kazam_client_bind() sends integer64 values as the server's doubles", {
  skip_if_not_installed("bit64")
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "SELECT ? AS a")
  value <- bit64::as.integer64(c(1, NA, 2^40))
  kazam_client_bind(stmt, list(list(type = "BIGINT", value = value)))
  kazam_client_execute(stmt)
  expect_identical(kazam_client_fetch(stmt, -1)$columns, list(c(1, NA, 2^40)))
  kazam_client_finalize(stmt)
})

test_that("kazam_client_bind() warns only beyond 2^53, after the server accepted the values", {
  skip_if_not_installed("bit64")
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "SELECT ? AS a")
  exact <- bit64::as.integer64(c("9007199254740992", "-9007199254740992"))
  expect_no_warning(
    kazam_client_bind(stmt, list(list(type = "BIGINT", value = exact)))
  )
  kazam_client_execute(stmt)
  expect_identical(kazam_client_fetch(stmt, -1)$columns, list(c(2^53, -2^53)))

  beyond <- bit64::as.integer64(c("9007199254740993", "9007199254740995"))
  expect_warning(
    kazam_client_bind(stmt, list(list(type = "BIGINT", value = beyond))),
    "beyond 2\\^53"
  )

  # A bind that the server refuses does not warn.
  expect_error(
    expect_no_warning(
      kazam_client_bind(
        stmt,
        list(
          list(type = "BIGINT", value = beyond),
          list(type = "BIGINT", value = beyond)
        )
      )
    )
  )
  kazam_client_finalize(stmt)
})

test_that("kazam_client_tables() lists the tables of the connection", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  expect_identical(kazam_client_tables(con), character())
  stmt <- kazam_client_prepare(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  kazam_client_execute(stmt)
  kazam_client_finalize(stmt)
  expect_identical(kazam_client_tables(con), "t")
  kazam_client_disconnect(con)
  expect_error(kazam_client_tables(con), "not open")
})

test_that("kazam_client_table_exists() asks the server about a table", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  expect_false(kazam_client_table_exists(con, "t"))
  stmt <- kazam_client_prepare(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  kazam_client_execute(stmt)
  kazam_client_finalize(stmt)
  expect_true(kazam_client_table_exists(con, "T"))
  kazam_client_disconnect(con)
  expect_error(kazam_client_table_exists(con, "t"), "not open")
})

test_that("kazam_client_drop_table() sends Kazam's DROP statement", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  kazam_client_exec(con, "CREATE TABLE \"with \"\"quotes\"\"\" (a INTEGER)")
  kazam_client_exec(con, "CREATE TABLE t (a INTEGER)")
  kazam_client_exec(con, "CREATE TEMPORARY TABLE t (b INTEGER)")

  # The name is quoted by the client, quotes inside included.
  kazam_client_drop_table(con, "with \"quotes\"")
  expect_false(kazam_client_table_exists(con, "with \"quotes\""))

  # A bare name finds the temporary table first, regardless of case.
  kazam_client_drop_table(con, "T")
  expect_identical(kazam_client_table_columns(con, "t")$names, "a")

  # temporary = TRUE never reaches the shared table.
  expect_error(kazam_client_drop_table(con, "t", temporary = TRUE), "not found")
  kazam_client_drop_table(con, "t", temporary = TRUE, fail_if_missing = FALSE)
  expect_true(kazam_client_table_exists(con, "t"))

  kazam_client_drop_table(con, "t")
  expect_error(kazam_client_drop_table(con, "t"), "not found")
  kazam_client_drop_table(con, "t", fail_if_missing = FALSE)
  expect_identical(kazam_client_tables(con), character())

  kazam_client_disconnect(con)
  expect_error(kazam_client_drop_table(con, "t"), "closed")
})

test_that("kazam_client_table_columns() describes a table", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  stmt <- kazam_client_prepare(con, "CREATE TEMPORARY TABLE t (z DOUBLE, a DATE)")
  kazam_client_execute(stmt)
  kazam_client_finalize(stmt)
  expect_identical(
    kazam_client_table_columns(con, "t"),
    list(names = c("z", "a"), types = c("DOUBLE", "DATE"))
  )
  expect_error(kazam_client_table_columns(con, "u"), "Table not found")
})

test_that("kazam_client_begin() starts a transaction on the server", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  kazam_client_begin(con)
  # The server knows about the transaction, the client keeps no state.
  expect_error(kazam_client_begin(con), "already active")
  expect_error(kazam_client_exec(con, "BEGIN TRANSACTION"), "already active")
  kazam_client_disconnect(con)
  expect_error(kazam_client_begin(con), "closed")
})

test_that("kazam_client_commit() commits the transaction on the server", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  expect_error(kazam_client_commit(con), "No transaction is active")
  kazam_client_begin(con)
  kazam_client_exec(con, "CREATE TABLE t (a INTEGER)")
  kazam_client_commit(con)
  expect_identical(kazam_client_tables(con), "t")
  expect_error(kazam_client_commit(con), "No transaction is active")
  kazam_client_disconnect(con)
  expect_error(kazam_client_commit(con), "closed")
})

test_that("kazam_client_rollback() rolls the transaction back on the server", {
  con <- kazam_client_connect(":memory:")
  on.exit(kazam_client_disconnect(con))
  expect_error(kazam_client_rollback(con), "No transaction is active")
  kazam_client_begin(con)
  kazam_client_exec(con, "CREATE TABLE t (a INTEGER)")
  kazam_client_rollback(con)
  expect_identical(kazam_client_tables(con), character())
  expect_error(kazam_client_rollback(con), "No transaction is active")
  kazam_client_disconnect(con)
  expect_error(kazam_client_rollback(con), "closed")
})
