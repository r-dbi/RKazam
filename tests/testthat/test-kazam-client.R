test_that("the client reports its version as a string", {
  version <- kazam_client_version()
  expect_type(version, "character")
  expect_length(version, 1)
  expect_s3_class(package_version(version), "package_version")
})
