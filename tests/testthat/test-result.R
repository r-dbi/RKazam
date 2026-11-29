test_that("a query whose parameters can't be bound leaves no open result set", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  expect_error(DBI::dbGetQuery(con, "SELECT ?", params = list(1, 2)))
  expect_null(con@state$result)
  expect_warning(DBI::dbGetQuery(con, "SELECT 1"), NA)
})
