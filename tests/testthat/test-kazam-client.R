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
