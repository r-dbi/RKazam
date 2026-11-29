test_that("the server lists its data types on request", {
  reply <- kazam_server_request(NULL, list(op = "types"))
  expect_true(reply$ok)
  expect_identical(reply$types, names(kazam_server_types))
})

test_that("the server answers unknown requests with an error reply", {
  reply <- kazam_server_request(NULL, list(op = "nonsense"))
  expect_false(reply$ok)
  expect_match(reply$message, "nonsense")
})
