test_that("a query whose parameters can't be bound leaves no open result set", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  expect_error(DBI::dbGetQuery(con, "SELECT ?", params = list(1, 2)))
  expect_null(con@state$result)
  expect_warning(DBI::dbGetQuery(con, "SELECT 1"), NA)
})

test_that("dbFetch() accepts only a numeric or logical NA as `n`", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))

  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  expect_error(DBI::dbFetch(res, n = NA_character_))
  expect_equal(DBI::dbFetch(res, n = NA_integer_), data.frame(a = 1L))
})
