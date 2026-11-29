test_that("connections to a relative path share one database", {
  withr::local_dir(withr::local_tempdir())

  con1 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  con2 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  DBI::dbWriteTable(con1, "t", data.frame(a = 1L))
  expect_true(DBI::dbExistsTable(con2, "t"))

  # The working directory may change while the connections are open
  withr::with_dir(tempdir(), {
    expect_error(DBI::dbDisconnect(con1), NA)
    expect_error(DBI::dbDisconnect(con2), NA)
  })

  # The file is closed and can be opened again
  con3 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  expect_true(DBI::dbExistsTable(con3, "t"))
  DBI::dbDisconnect(con3)
})
