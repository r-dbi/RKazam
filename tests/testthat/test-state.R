test_that("each new object gets its own state", {
  con1 <- KazamConnection()
  con2 <- KazamConnection()
  expect_false(identical(con1@state, con2@state))

  res1 <- KazamResult(con1, "SELECT 1")
  res2 <- KazamResult(con1, "SELECT 1")
  expect_false(identical(res1@state, res2@state))

  res1 <- KazamResultArrow(con1, "SELECT 1")
  res2 <- KazamResultArrow(con1, "SELECT 1")
  expect_false(identical(res1@state, res2@state))
})

test_that("each object created with new() gets its own state", {
  for (class in c("KazamConnection", "KazamResult", "KazamResultArrow")) {
    expect_false(identical(new(class)@state, new(class)@state), label = class)
  }
})

test_that("an object keeps its state when initialized again or copied with new()", {
  for (class in c("KazamConnection", "KazamResult", "KazamResultArrow")) {
    obj <- new(class)
    expect_true(identical(initialize(obj)@state, obj@state), label = class)
    expect_true(identical(new(class, obj)@state, obj@state), label = class)
  }

  con <- KazamConnection()
  expect_true(identical(initialize(con, dbname = "a")@state, con@state))
})
