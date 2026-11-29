test_that("connections to a relative path share one database", {
  withr::local_dir(withr::local_tempdir())

  con1 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  withr::defer(if (DBI::dbIsValid(con1)) DBI::dbDisconnect(con1))
  con2 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  withr::defer(if (DBI::dbIsValid(con2)) DBI::dbDisconnect(con2))
  DBI::dbWriteTable(con1, "t", data.frame(a = 1L))
  expect_true(DBI::dbExistsTable(con2, "t"))

  # The working directory may change while the connections are open
  withr::with_dir(tempdir(), {
    expect_error(DBI::dbDisconnect(con1), NA)
    expect_error(DBI::dbDisconnect(con2), NA)
  })

  # The file is closed and can be opened again
  con3 <- DBI::dbConnect(Kazam(), "rel.duckdb")
  withr::defer(if (DBI::dbIsValid(con3)) DBI::dbDisconnect(con3))
  expect_true(DBI::dbExistsTable(con3, "t"))
})

test_that("a symbolic link and its target share one database", {
  skip_on_os("windows")
  withr::local_dir(withr::local_tempdir())

  con1 <- DBI::dbConnect(Kazam(), "real.duckdb")
  withr::defer(if (DBI::dbIsValid(con1)) DBI::dbDisconnect(con1))
  DBI::dbWriteTable(con1, "t", data.frame(a = 1L))
  if (!suppressWarnings(file.symlink("real.duckdb", "link.duckdb"))) {
    skip("Can't create symbolic links")
  }

  con2 <- DBI::dbConnect(Kazam(), "link.duckdb")
  withr::defer(if (DBI::dbIsValid(con2)) DBI::dbDisconnect(con2))
  expect_true(DBI::dbExistsTable(con2, "t"))
})

test_that("an empty `dbname` means an in-memory database", {
  withr::local_dir(withr::local_tempdir())

  con <- DBI::dbConnect(Kazam(), "")
  withr::defer(if (DBI::dbIsValid(con)) DBI::dbDisconnect(con))
  DBI::dbWriteTable(con, "t", data.frame(a = 1L))
  expect_true(DBI::dbExistsTable(con, "t"))
  expect_length(dir(all.files = TRUE, no.. = TRUE), 0L)
})

test_that("a dangling symbolic link and its future target share one database", {
  skip_on_os("windows")
  withr::local_dir(withr::local_tempdir())

  if (!suppressWarnings(file.symlink("target.duckdb", "dangling.duckdb"))) {
    skip("Can't create symbolic links")
  }
  con1 <- DBI::dbConnect(Kazam(), "dangling.duckdb")
  withr::defer(if (DBI::dbIsValid(con1)) DBI::dbDisconnect(con1))
  DBI::dbWriteTable(con1, "t", data.frame(a = 1L))

  con2 <- DBI::dbConnect(Kazam(), "target.duckdb")
  withr::defer(if (DBI::dbIsValid(con2)) DBI::dbDisconnect(con2))
  expect_true(DBI::dbExistsTable(con2, "t"))
})
