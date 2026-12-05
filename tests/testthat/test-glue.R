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
