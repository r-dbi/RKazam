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
