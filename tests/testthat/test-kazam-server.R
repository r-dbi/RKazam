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

test_that("sessions on the same name share a database", {
  id1 <- kazam_server_request(NULL, list(op = "open_session", dbname = "test-shared"))$session
  id2 <- kazam_server_request(NULL, list(op = "open_session", dbname = "test-shared"))$session
  expect_false(identical(id1, id2))
  session1 <- get(id1, envir = kazam_server_sessions)
  session2 <- get(id2, envir = kazam_server_sessions)
  expect_identical(session1$database, session2$database)
  expect_false(identical(session1$temp_tables, session2$temp_tables))
})

test_that("each in-memory session gets a private database", {
  id1 <- kazam_server_request(NULL, list(op = "open_session", dbname = ":memory:"))$session
  id2 <- kazam_server_request(NULL, list(op = "open_session", dbname = ":memory:"))$session
  session1 <- get(id1, envir = kazam_server_sessions)
  session2 <- get(id2, envir = kazam_server_sessions)
  expect_false(identical(session1$database, session2$database))
})

test_that("the server reports whether a session is open", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  expect_true(kazam_server_request(id, list(op = "session_status"))$open)
  expect_false(
    kazam_server_request("session-none", list(op = "session_status"))$open
  )
  expect_false(kazam_server_request(NULL, list(op = "session_status"))$open)
})

test_that("the server rejects a bad database name with an error reply", {
  for (dbname in list(NULL, NA_character_, c("a", "b"), 1)) {
    reply <- kazam_server_request(
      NULL,
      list(op = "open_session", dbname = dbname)
    )
    expect_false(reply$ok)
    expect_match(reply$message, "database name")
  }
})

test_that("asking about an empty or missing session id is not an error", {
  expect_false(kazam_server_request("", list(op = "session_status"))$open)
  expect_false(
    kazam_server_request(NA_character_, list(op = "session_status"))$open
  )
})

test_that("closing a session removes it from the server", {
  n <- length(kazam_server_sessions)
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  expect_true(kazam_server_request(id, list(op = "close_session"))$ok)
  expect_false(kazam_server_request(id, list(op = "session_status"))$open)
  expect_length(kazam_server_sessions, n)
  # Closing again is allowed.
  expect_true(kazam_server_request(id, list(op = "close_session"))$ok)
})

test_that("a named database outlives its sessions", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = "test-outlives")
  )$session
  database <- get(id, envir = kazam_server_sessions)$database
  kazam_server_request(id, list(op = "close_session"))
  expect_identical(
    get("test-outlives", envir = kazam_server_databases),
    database
  )
})

test_that("the server reports its version", {
  reply <- kazam_server_request(NULL, list(op = "server_version"))
  expect_true(reply$ok)
  expect_identical(reply$version, kazam_server_version)
})
