library("testthat")

results <- test_check("RKazam")

# testthat counts a test as failed only if its last expectation failed.
# Many DBItest tests check in on.exit() that a result can still be cleared,
# which adds a success after an error, so test_check() alone misses that error.
# Every expectation is checked here instead.
broken <- unlist(lapply(results, function(test) {
  vapply(
    test$results,
    function(e) inherits(e, c("expectation_failure", "expectation_error")),
    logical(1)
  )
}))
if (any(broken)) {
  stop(sum(broken), " expectations failed or errored.", call. = FALSE)
}
