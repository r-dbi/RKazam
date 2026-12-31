test_that("a driver is always valid", {
  expect_true(glue_driver_is_valid(Kazam()))
  expect_true(DBI::dbIsValid(Kazam()))
})

test_that("driver info reports the package and client versions", {
  info <- glue_driver_info(Kazam())
  expect_equal(info$driver.version, utils::packageVersion("RKazam"))
  expect_equal(info$client.version, package_version(kazam_client_version()))
  expect_identical(DBI::dbGetInfo(Kazam()), info)
})

test_that("R types map to Kazam SQL types", {
  expect_identical(glue_data_type(TRUE), "BOOLEAN")
  expect_identical(glue_data_type(1L), "INTEGER")
  expect_identical(glue_data_type(1.5), "DOUBLE")
  expect_identical(glue_data_type("a"), "VARCHAR")
  expect_identical(glue_data_type(factor("a")), "VARCHAR")
  expect_identical(glue_data_type(list(as.raw(1:3), NULL)), "BLOB")
  expect_identical(glue_data_type(as.Date("2020-01-01")), "DATE")
  expect_identical(glue_data_type(as.difftime(1, units = "secs")), "TIME")
  expect_identical(glue_data_type(Sys.time()), "TIMESTAMP")
  expect_identical(glue_data_type(I(1L)), "INTEGER")
  expect_identical(
    glue_data_type(data.frame(a = 1L, b = "x")),
    c(a = "INTEGER", b = "VARCHAR")
  )
  expect_error(glue_data_type(NULL), "Kazam SQL type")
  expect_error(glue_data_type(list(1)), "Kazam SQL type")
})

test_that("a connection maps R types like the driver", {
  con <- DBI::dbConnect(Kazam())
  expect_identical(DBI::dbDataType(con, 1L), "INTEGER")
  expect_identical(
    DBI::dbDataType(con, data.frame(a = 1L, b = "x")),
    DBI::dbDataType(Kazam(), data.frame(a = 1L, b = "x"))
  )
})
