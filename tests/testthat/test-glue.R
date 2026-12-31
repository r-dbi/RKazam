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

test_that("each new connection object gets its own state", {
  expect_false(identical(new("KazamConnection")@state, new("KazamConnection")@state))

  con <- new("KazamConnection")
  expect_true(identical(initialize(con)@state, con@state))
  expect_true(identical(new("KazamConnection", con)@state, con@state))
})

test_that("connecting opens a client connection and keeps it in the state", {
  con <- DBI::dbConnect(Kazam())
  expect_identical(con@dbname, ":memory:")
  expect_s3_class(con@state$client, "kazam_connection")

  con2 <- DBI::dbConnect(Kazam())
  expect_false(identical(con@state, con2@state))

  expect_error(DBI::dbConnect(Kazam(), dbname = 1), "dbname")
  expect_output(print(DBI::dbConnect(Kazam(), dbname = "test-show")), "test-show")
})

test_that("a connection is valid while its client handle is open", {
  con <- DBI::dbConnect(Kazam())
  expect_true(DBI::dbIsValid(con))
  expect_false(DBI::dbIsValid(new("KazamConnection")))
  expect_false(DBI::dbIsValid(unserialize(serialize(con, NULL))))
})

test_that("disconnecting closes the client handle and forgets it", {
  con <- DBI::dbConnect(Kazam())
  client <- con@state$client
  glue_disconnect(con)
  expect_null(con@state$client)
  expect_false(kazam_client_is_open(client))
  expect_false(DBI::dbIsValid(con))
  # A connection without a client handle has nothing to close.
  expect_silent(glue_disconnect(con))
})

test_that("dbDisconnect() cleans up before it warns about a lost session", {
  con <- DBI::dbConnect(Kazam())
  # The server ends the session, but the client still holds its handle.
  kazam_server_request(con@state$client$session, list(op = "close_session"))
  # Like `options(warn = 2)`, the handler leaves dbDisconnect() at the warning.
  message <- tryCatch(DBI::dbDisconnect(con), warning = conditionMessage)
  expect_match(message, "already closed")
  expect_null(con@state$client)
})

test_that("connection info reports the server version and the database name", {
  con <- DBI::dbConnect(Kazam(), dbname = "test-info")
  info <- DBI::dbGetInfo(con)
  expect_identical(
    info$db.version,
    kazam_client_server_version(con@state$client)
  )
  expect_identical(info$dbname, "test-info")
  expect_true(all(is.na(unlist(info[c("username", "host", "port")]))))
  expect_false("password" %in% names(info))
  DBI::dbDisconnect(con)
  expect_error(DBI::dbGetInfo(con), "closed")
})
