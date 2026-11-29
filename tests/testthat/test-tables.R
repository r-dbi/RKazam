test_that("a failing overwrite keeps the old table", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  DBI::dbWriteTable(con, "t", data.frame(a = 1L))
  expect_error(DBI::dbWriteTable(
    con, "t", data.frame(a = 2L),
    overwrite = TRUE, field.types = c(a = "NO_SUCH_TYPE")
  ))
  expect_equal(DBI::dbReadTable(con, "t"), data.frame(a = 1L))
})

test_that("dbWriteTable() takes part in a transaction of the caller", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  DBI::dbBegin(con)
  DBI::dbWriteTable(con, "t", data.frame(a = 1L))
  DBI::dbRollback(con)
  expect_false(DBI::dbExistsTable(con, "t"))
})

test_that("dbWriteTable() closes its transaction when a warning ends the call", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  # The open result set is cleared with a warning while writing
  res <- DBI::dbSendQuery(con, "SELECT 1")
  tryCatch(
    DBI::dbWriteTable(con, "t", data.frame(a = 1L)),
    warning = function(w) NULL
  )
  expect_false(con@state$in_transaction)
  expect_false(DBI::dbExistsTable(con, "t"))

  # Later writes are not caught in a stale transaction
  DBI::dbWriteTable(con, "u", data.frame(a = 1L))
  expect_false(con@state$in_transaction)
})

test_that("a failing commit in dbWriteTable() ends the transaction and is reported", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  # A COMMIT that fails after the store has ended the transaction
  local_mocked_bindings(kazam_store_execute = function(store, sql) {
    if (sql == "COMMIT") {
      DBI::dbExecute(store, "ROLLBACK")
      stop("COMMIT failed")
    }
    DBI::dbExecute(store, sql)
  })

  expect_error(DBI::dbWriteTable(con, "t", data.frame(a = 1L)), "COMMIT failed")
  expect_false(con@state$in_transaction)
  expect_error(DBI::dbBegin(con), NA)
  DBI::dbRollback(con)
})
