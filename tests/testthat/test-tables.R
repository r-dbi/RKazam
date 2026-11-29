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
