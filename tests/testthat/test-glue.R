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
test_that("sending a query keeps the executed statement in the result's state", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(con, "SELECT 1.5 AS a")
  expect_s4_class(res, "KazamResult")
  expect_s3_class(res@state$statement, "kazam_statement")
  expect_identical(res@state$statement$columns$types, "DOUBLE")
  expect_identical(con@state$result, res@state)
  expect_false(identical(new("KazamResult")@state, new("KazamResult")@state))

  expect_error(DBI::dbSendQuery(con, NA_character_), "single string")
  expect_error(
    DBI::dbSendQuery(con, c("SELECT 1", "SELECT 2")),
    "single string"
  )
  expect_warning(DBI::dbDisconnect(con), "open result")
  expect_error(DBI::dbSendQuery(con, "SELECT 1"), "closed")
})

test_that("a statement with placeholders waits for values before executing", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(con, "SELECT ? AS a")
  expect_null(res@state$statement$columns)
  expect_warning(DBI::dbDisconnect(con), "open result")
})

test_that("only one result can be open per connection", {
  con <- DBI::dbConnect(Kazam())
  res1 <- DBI::dbSendQuery(con, "SELECT 1")
  expect_warning(res2 <- DBI::dbSendQuery(con, "SELECT 2"), "previous result")
  expect_null(res1@state$statement)
  expect_s3_class(res2@state$statement, "kazam_statement")
  # The open result is closed before the new query runs, even if that fails.
  expect_warning(
    expect_error(DBI::dbSendQuery(con, "SELECT * FROM nope"), "nope"),
    "previous result"
  )
  expect_null(res2@state$statement)
  expect_no_warning(DBI::dbDisconnect(con))
})

test_that("a query does not run if the warning about the open result is an error", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(con, "SELECT 1")
  # Like `options(warn = 2)`, the handler leaves dbSendQuery() at the warning.
  message <- tryCatch(DBI::dbSendQuery(con, "SELECT 2"), warning = conditionMessage)
  expect_match(message, "previous result")
  # The old result is closed, and the server has not seen a second statement.
  expect_null(res@state$statement)
  session <- get(con@state$client$session, envir = kazam_server_sessions)
  expect_identical(session$last_statement, 1)
  expect_no_warning(DBI::dbDisconnect(con))
})

test_that("dbDisconnect() disconnects before it warns about an open result", {
  con <- DBI::dbConnect(Kazam())
  DBI::dbSendQuery(con, "SELECT 1")
  # Like `options(warn = 2)`, the handler leaves dbDisconnect() at the warning.
  message <- tryCatch(DBI::dbDisconnect(con), warning = conditionMessage)
  expect_match(message, "open result")
  expect_false(DBI::dbIsValid(con))
})

test_that("dbFetch() returns data frames of the types DBI asks for", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(
    con,
    paste(
      "SELECT 1 AS a, 1.5 AS b, 'x' AS c, TRUE AS d,",
      "CAST('2020-01-01' AS DATE) AS e, CAST('12:34:56' AS TIME) AS f,",
      "CAST('2020-01-01 12:00:00' AS TIMESTAMP) AS g,",
      "CAST(X'0102' AS BLOB) AS h,",
      "10000000000 AS i"
    )
  )
  df <- DBI::dbFetch(res, 0)
  expect_identical(nrow(df), 0L)
  expect_identical(names(df), letters[1:9])
  df <- DBI::dbFetch(res)
  expect_identical(df$a, 1L)
  expect_identical(df$b, 1.5)
  expect_identical(df$c, "x")
  expect_identical(df$d, TRUE)
  expect_identical(df$e, as.Date("2020-01-01"))
  expect_s3_class(df$f, "hms")
  expect_equal(as.numeric(df$f), 12 * 3600 + 34 * 60 + 56)
  expect_identical(df$g, as.POSIXct("2020-01-01 12:00:00", tz = "UTC"))
  expect_identical(df$h, list(as.raw(1:2)))
  expect_identical(df$i, 1e10)
  # Fetching after the end gives zero rows.
  expect_identical(nrow(DBI::dbFetch(res)), 0L)
  expect_warning(DBI::dbDisconnect(con), "open result")
})

test_that("rows are fetched again if the warning about them is an error", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(
    con,
    "SELECT 1 AS a UNION ALL SELECT 9007199254740993 UNION ALL SELECT 3"
  )
  expect_identical(DBI::dbFetch(res, 1)$a, 1)
  # Like `options(warn = 2)`, the handler leaves dbFetch() at the warning.
  message <- tryCatch(DBI::dbFetch(res, 1), warning = conditionMessage)
  expect_match(message, "2\\^53")
  expect_identical(DBI::dbGetRowCount(res), 1L)
  expect_warning(rows <- DBI::dbFetch(res), "2\\^53")
  expect_identical(rows$a, c(2^53, 3))
  expect_identical(DBI::dbGetRowCount(res), 3L)
  expect_warning(DBI::dbDisconnect(con), "open result")
})

test_that("dbFetch() fetches partially and checks `n`", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(
    con,
    "SELECT 1 AS a UNION ALL SELECT 2 UNION ALL SELECT 3"
  )
  expect_identical(DBI::dbFetch(res, 2)$a, 1:2)
  expect_identical(DBI::dbFetch(res, Inf)$a, 3L)
  expect_error(DBI::dbFetch(res, -2), "whole number")
  expect_error(DBI::dbFetch(res, 1.5), "whole number")
  expect_error(DBI::dbFetch(res, 1:3), "whole number")
  expect_warning(DBI::dbDisconnect(con), "open result")
})

test_that("the `bigint` argument decides how 64-bit integers are returned", {
  fetch_bigint <- function(bigint, sql = "SELECT 10000000000 AS a") {
    con <- DBI::dbConnect(Kazam(), bigint = bigint)
    res <- DBI::dbSendQuery(con, sql)
    on.exit(suppressWarnings(DBI::dbDisconnect(con)))
    DBI::dbFetch(res)$a
  }
  expect_identical(fetch_bigint("numeric"), 1e10)
  expect_identical(fetch_bigint("character"), "10000000000")
  expect_identical(
    fetch_bigint("integer", "SELECT CAST(3 AS BIGINT) AS a"),
    3L
  )
  # Overflow gives NA silently, as the DBI specification asks.
  expect_silent(
    out <- fetch_bigint("integer", "SELECT CAST(3000000000 AS BIGINT) AS a")
  )
  expect_identical(out, NA_integer_)
  expect_silent(fetch_bigint("integer", "SELECT CAST(NULL AS BIGINT) AS a"))
  expect_warning(
    fetch_bigint("numeric", "SELECT 1234567890123456789 AS a"),
    "2\\^53"
  )
  expect_warning(
    fetch_bigint("numeric", "SELECT 9007199254740992 AS a"),
    "2\\^53"
  )
  expect_error(DBI::dbConnect(Kazam(), bigint = "nope"), "must be one of")
  expect_error(
    DBI::dbConnect(Kazam(), bigint = NA_character_),
    "must be one of"
  )
  expect_error(
    DBI::dbConnect(Kazam(), bigint = c("numeric", "integer")),
    "must be one of"
  )

  skip_if_not_installed("bit64")
  expect_s3_class(fetch_bigint("integer64"), "integer64")
})

test_that("only `bigint = \"integer64\"` needs bit64", {
  local_mocked_bindings(glue_has_bit64 = function() FALSE)
  expect_error(DBI::dbConnect(Kazam(), bigint = "integer64"), "needs the bit64 package")
  for (bigint in c("numeric", "integer", "character")) {
    expect_no_error(DBI::dbDisconnect(DBI::dbConnect(Kazam(), bigint = bigint)))
  }
})

test_that("an out-of-range placeholder is an error, not a crash", {
  con <- DBI::dbConnect(Kazam())
  expect_error(DBI::dbSendQuery(con, "SELECT $99999999999"), "parameter number")
  DBI::dbDisconnect(con)
})

test_that("dbClearResult() frees the statement on the server, once", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  id <- res@state$statement$id
  statements <- kazam_server_session(con@state$client$session)$statements
  expect_true(exists(id, envir = statements, inherits = FALSE))

  expect_invisible(expect_true(DBI::dbClearResult(res)))
  expect_false(exists(id, envir = statements, inherits = FALSE))
  expect_null(res@state$statement)
  expect_null(con@state$result)
  expect_error(DBI::dbFetch(res), "cleared")

  expect_warning(
    expect_invisible(expect_true(DBI::dbClearResult(res))),
    "already been cleared"
  )
  # No warnings once the result is gone: neither a new query nor disconnecting.
  expect_warning(res <- DBI::dbSendQuery(con, "SELECT 2 AS a"), NA)
  DBI::dbClearResult(res)
})

test_that("clearing a result that was replaced leaves the open one alone", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res1 <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_warning(res2 <- DBI::dbSendQuery(con, "SELECT 2 AS a"), "previous")
  expect_warning(DBI::dbClearResult(res1), "already been cleared")
  expect_identical(con@state$result, res2@state)
  expect_identical(DBI::dbFetch(res2)$a, 2L)
  DBI::dbClearResult(res2)
})

test_that("dbHasCompleted() follows fetching and fails once cleared", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a UNION ALL SELECT 2")
  expect_false(DBI::dbHasCompleted(res))
  DBI::dbFetch(res, 1)
  expect_false(DBI::dbHasCompleted(res))
  DBI::dbFetch(res, 1)
  expect_true(DBI::dbHasCompleted(res))

  DBI::dbClearResult(res)
  expect_error(DBI::dbHasCompleted(res), "cleared")
})

test_that("dbIsValid() is TRUE for an open result, FALSE once cleared or closed", {
  con <- DBI::dbConnect(Kazam())
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_true(DBI::dbIsValid(res))
  DBI::dbClearResult(res)
  expect_false(DBI::dbIsValid(res))

  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_warning(res2 <- DBI::dbSendQuery(con, "SELECT 2 AS a"), "previous")
  expect_false(DBI::dbIsValid(res))
  expect_true(DBI::dbIsValid(res2))

  expect_warning(DBI::dbDisconnect(con), "open result")
  expect_false(DBI::dbIsValid(res2))
})

test_that("dbGetStatement() returns the SQL text and fails once cleared", {
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQuery(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetStatement(res), "SELECT 1 AS a")
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetStatement(res), "cleared")
})

test_that("glue_column_info() names the R classes that dbFetch() returns", {
  con <- dbConnect(Kazam())
  res <- dbSendQuery(
    con,
    paste(
      "SELECT TRUE AS b, 1 AS i, 1.5 AS d, 'x' AS s,",
      "CAST('2020-01-01' AS DATE) AS dt, CAST('12:00:00' AS TIME) AS t,",
      "CAST('2020-01-01 12:00:00' AS TIMESTAMP) AS ts, CAST(1 AS BIGINT) AS bi"
    )
  )
  info <- glue_column_info(res)
  expect_identical(names(info), c("name", "type"))
  expect_identical(info$name, c("b", "i", "d", "s", "dt", "t", "ts", "bi"))
  data <- dbFetch(res)
  expect_identical(info$type, unname(vapply(data, function(x) class(x)[[1]], "")))
  dbClearResult(res)
  expect_error(glue_column_info(res), "cleared")
  dbDisconnect(con)
})

test_that("glue_column_class() follows the `bigint` argument", {
  expect_identical(glue_column_class("BIGINT", "integer64"), "integer64")
  expect_identical(glue_column_class("BLOB"), "list")
  expect_error(glue_column_class("FOO"), "Unknown column type")
})

test_that("glue_row_count() counts fetched rows until the result is cleared", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  res <- dbSendQuery(con, "SELECT 1 AS a UNION ALL SELECT 2")
  expect_identical(glue_row_count(res), 0L)
  dbFetch(res, n = 1)
  expect_identical(glue_row_count(res), 1L)
  dbFetch(res)
  expect_identical(DBI::dbGetRowCount(res), 2L)
  dbClearResult(res)
  expect_error(glue_row_count(res), "cleared")
})

test_that("a statement's result has no rows, and fetching from it warns", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  res <- dbSendStatement(con, "CREATE TABLE t (a INTEGER)")
  expect_true(dbHasCompleted(res))
  expect_identical(dbGetRowCount(res), 0L)
  expect_identical(nrow(dbColumnInfo(res)), 0L)
  expect_warning(rows <- dbFetch(res), "statement")
  expect_identical(rows, data.frame())
  dbClearResult(res)

  expect_error(
    dbSendStatement(con, "CREATE TABLE t (a INTEGER)"),
    "already exists"
  )
  expect_error(dbSendStatement(con, NA_character_), "single string")
})

test_that("dbRemoveTable() validates its options", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbExecute(con, "CREATE TABLE t (a INTEGER)")
  expect_error(dbRemoveTable(con, "t", temporary = NA), "`temporary`")
  expect_error(dbRemoveTable(con, "t", temporary = c(TRUE, FALSE)), "`temporary`")
  expect_error(dbRemoveTable(con, "t", fail_if_missing = "no"), "`fail_if_missing`")
  expect_true(dbRemoveTable(con, "t"))
  expect_error(dbRemoveTable(con, "t"), "not found")
})

test_that("tables created by statements are read back with their types", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  run <- function(sql) dbClearResult(dbSendStatement(con, sql))
  run("CREATE TABLE t (a DOUBLE, b VARCHAR, d DATE, l BOOLEAN, i INTEGER)")
  run(
    "INSERT INTO t VALUES (1.5, 'x', '2020-01-01', TRUE, 1), (NULL, NULL, NULL, NULL, 2)"
  )
  expect_identical(
    dbGetQuery(con, "SELECT * FROM t"),
    data.frame(
      a = c(1.5, NA),
      b = c("x", NA),
      d = as.Date(c("2020-01-01", NA)),
      l = c(TRUE, NA),
      i = 1:2
    )
  )
  run("DROP TABLE t")
  expect_error(dbGetQuery(con, "SELECT * FROM t"), "Table not found")
})

test_that("glue_rows_affected() reports changed rows until the result is cleared", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  res <- dbSendStatement(
    con,
    "CREATE TABLE t AS SELECT 1 AS a UNION ALL SELECT 2"
  )
  expect_identical(glue_rows_affected(res), 2L)
  dbClearResult(res)
  expect_error(glue_rows_affected(res), "cleared")
  res <- dbSendQuery(con, "SELECT * FROM t")
  expect_identical(DBI::dbGetRowsAffected(res), 0L)
  dbClearResult(res)
})

test_that("glue_param() converts R vectors to typed values in server storage", {
  expect_identical(
    glue_param(c(TRUE, NA)),
    list(type = "BOOLEAN", value = c(TRUE, NA))
  )
  expect_identical(glue_param(factor("a")), list(type = "VARCHAR", value = "a"))
  expect_identical(glue_param(I(1:2)), list(type = "INTEGER", value = 1:2))
  expect_identical(
    glue_param(as.Date("1970-01-03")),
    list(type = "DATE", value = 2)
  )
  expect_identical(
    glue_param(as.POSIXct("1970-01-01 01:00:00", tz = "Europe/Zurich")),
    list(type = "TIMESTAMP", value = 0)
  )
  expect_identical(
    glue_param(as.difftime(2, units = "mins")),
    list(type = "TIME", value = 120)
  )
  expect_identical(
    glue_param(list(as.raw(1), NULL)),
    list(type = "BLOB", value = list(as.raw(1), NULL))
  )
  expect_error(glue_param(list(1)), "Can't map")
})

test_that("dbBind() checks params, and binding again starts over", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  res <- dbSendQuery(con, "SELECT ? AS a, ? AS b")
  expect_error(dbBind(res, sum), "must be a list")
  # An atomic vector holds one value per placeholder.
  dbBind(res, c(1.5, 2.5))
  expect_identical(dbFetch(res), data.frame(a = 1.5, b = 2.5))
  expect_error(dbBind(res, list(1)), "2 placeholders, but `params` has 1 value.", fixed = TRUE)
  expect_error(dbBind(res, list(a = 1, b = 2)), "must not be named")
  expect_error(dbBind(res, list(1, 2:3)), "same length")
  expect_identical(dbBind(res, list(1:2, c("x", "y"))), res)
  expect_identical(dbFetch(res, 1), data.frame(a = 1L, b = "x"))
  expect_warning(dbBind(res, list(3L, factor("z"))), "Factors")
  expect_identical(dbFetch(res), data.frame(a = 3L, b = "z"))
  expect_identical(dbGetRowCount(res), 1L)
  dbClearResult(res)
  expect_error(dbBind(res, list(1, 2)), "cleared")

  res <- dbSendQuery(con, "SELECT 1")
  expect_error(dbBind(res, list()), "no placeholders")
  dbClearResult(res)
})

test_that("params = binds right away, also for statements", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbExecute(con, "CREATE TABLE t (a INTEGER, b DATE)")
  expect_identical(
    dbExecute(
      con,
      "INSERT INTO t VALUES ($1, $2)",
      params = list(1:2, as.Date(c("2020-01-01", NA)))
    ),
    2L
  )
  expect_identical(
    dbGetQuery(con, "SELECT b FROM t WHERE a = ?", params = list(1L)),
    data.frame(b = as.Date("2020-01-01"))
  )
  # A failed bind leaves no open result behind.
  expect_error(
    dbGetQuery(con, "SELECT ?", params = list(1, 2)),
    "1 placeholder, but `params` has 2 values.",
    fixed = TRUE
  )
  expect_silent(dbClearResult(dbSendQuery(con, "SELECT 1")))
})

test_that("64-bit integers are bound correctly before bit64 is loaded", {
  skip_if_not_installed("bit64")
  # This process may have loaded bit64 already, and a fresh one needs an installed package.
  path <- getNamespaceInfo("RKazam", "path")
  skip_if_not(dir.exists(file.path(path, "Meta")), "RKazam is not installed")

  file <- tempfile(fileext = ".rds")
  script <- tempfile(fileext = ".R")
  on.exit(unlink(c(file, script)))
  saveRDS(bit64::as.integer64(c(5, NA)), file)
  code <- bquote({
    .libPaths(.(.libPaths()))
    library(RKazam, lib.loc = .(dirname(path)))
    x <- readRDS(.(file))
    stopifnot(!isNamespaceLoaded("bit64"))
    con <- DBI::dbConnect(Kazam())
    cat(DBI::dbGetQuery(con, "SELECT ? AS a", params = list(x))$a)
  })
  writeLines(deparse(code), script)
  rscript <- file.path(R.home("bin"), "Rscript")
  expect_identical(system2(rscript, shQuote(script), stdout = TRUE), "5 NA")
})

test_that("binding 64-bit integers beyond 2^53 warns once, before anything runs", {
  skip_if_not_installed("bit64")
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbExecute(con, "CREATE TABLE t (a BIGINT, b BIGINT)")
  big <- bit64::as.integer64(c("9007199254740993", NA))
  insert <- function() {
    dbExecute(con, "INSERT INTO t VALUES (?, ?)", params = list(big, big))
  }

  # Like `options(warn = 2)`, the handler leaves dbExecute() at the warning.
  expect_match(tryCatch(insert(), warning = conditionMessage), "beyond 2\\^53")
  expect_identical(nrow(dbReadTable(con, "t")), 0L)

  messages <- character()
  withCallingHandlers(insert(), warning = function(w) {
    messages <<- c(messages, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_identical(
    messages,
    "Values of 64-bit integers beyond 2^53 may be inexact."
  )
})

test_that("a statement is finalized if a warning about `params` ends the call", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  # Like `options(warn = 2)`, the handler leaves dbSendQuery() at the warning.
  message <- tryCatch(
    dbSendQuery(con, "SELECT ?", params = list(factor("a"))),
    warning = conditionMessage
  )
  expect_match(message, "Factors")
  session <- get(con@state$client$session, envir = kazam_server_sessions)
  expect_identical(ls(session$statements), character())
})

test_that("a failed dbBind() does not keep the count of the previous one", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbExecute(con, "CREATE TABLE t (a INTEGER)")
  res <- dbSendStatement(con, "INSERT INTO t VALUES (?)")
  dbBind(res, list(1:3))
  expect_identical(dbGetRowsAffected(res), 3L)
  expect_error(dbBind(res, list("x")), "Cannot convert")
  expect_identical(dbGetRowsAffected(res), NA_integer_)
  dbClearResult(res)
})

test_that("logical values compare with numbers as 0 and 1", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  expect_identical(
    dbGetQuery(
      con,
      "SELECT ? = 1 AS a, ? = 0 AS b, TRUE = 1 AS c",
      params = list(TRUE, FALSE)
    ),
    data.frame(a = TRUE, b = TRUE, c = TRUE)
  )
})

test_that("dbListTables() lists tables, also temporary ones", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  expect_identical(dbListTables(con), character())
  dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
  dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  expect_setequal(dbListTables(con), c("My Table", "t"))
  dbDisconnect(con)
  on.exit()
  expect_error(dbListTables(con), "closed")
})

test_that("dbListObjects() lists tables as Ids, none of them a prefix", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  objects <- dbListObjects(con)
  expect_identical(names(objects), c("table", "is_prefix"))
  expect_identical(nrow(objects), 0L)
  dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
  dbExecute(con, "CREATE TEMPORARY TABLE t (a INTEGER)")
  objects <- dbListObjects(con)
  expect_setequal(
    vapply(objects$table, function(x) x@name[["table"]], character(1)),
    c("My Table", "t")
  )
  expect_identical(objects$is_prefix, c(FALSE, FALSE))
  # Kazam has no schemas, so nothing lies below a prefix.
  expect_identical(nrow(dbListObjects(con, prefix = Id(schema = "s"))), 0L)
  expect_identical(nrow(dbListObjects(con, prefix = "s")), 0L)
  expect_error(dbListObjects(con, prefix = 1), "SQL, Id, or character")
  dbDisconnect(con)
  on.exit()
  expect_error(dbListObjects(con), "closed")
  expect_error(dbListObjects(con, prefix = Id(schema = "s")), "closed")
})

test_that("dbExistsTable() accepts plain, quoted, and Id names", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  expect_false(dbExistsTable(con, "My Table"))
  dbExecute(con, "CREATE TABLE \"My Table\" (a INTEGER)")
  expect_true(dbExistsTable(con, "My Table"))
  expect_true(dbExistsTable(con, dbQuoteIdentifier(con, "My Table")))
  expect_true(dbExistsTable(con, Id(table = "My Table")))
  expect_error(dbExistsTable(con, Id(schema = "s", table = "My Table")), "schemas")
  expect_error(dbExistsTable(con, c("a", "b")), "single")
  expect_error(dbExistsTable(con, ""), "must not be empty")
  dbDisconnect(con)
  on.exit()
  expect_error(dbExistsTable(con, "My Table"), "closed")
})

test_that("an Id must name a table", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbWriteTable(con, "s", data.frame(a = 1L))
  for (id in list(Id(schema = "s"), Id(column = "s"), Id(catalog = "s", table = "s"))) {
    expect_error(dbExistsTable(con, id), "must have a `table` component")
    expect_error(dbListFields(con, id), "must have a `table` component")
    expect_error(dbRemoveTable(con, id), "must have a `table` component")
    expect_error(
      dbWriteTable(con, id, data.frame(b = 2L), overwrite = TRUE),
      "must have a `table` component"
    )
  }
  expect_identical(dbReadTable(con, "s"), data.frame(a = 1L))

  # Without names, the only component is the table.
  expect_true(dbExistsTable(con, Id("s")))
  expect_identical(
    dbQuoteIdentifier(con, Id(table = "s", column = "a")),
    SQL("\"s\".\"a\"")
  )
  expect_true(dbRemoveTable(con, Id("s")))
  expect_false(dbExistsTable(con, "s"))
})

test_that("dbWriteTable(overwrite = TRUE) checks its arguments before it removes the table", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  old <- data.frame(a = 1:3)
  dbWriteTable(con, "t", old)
  overwrite <- function(value, ...) {
    dbWriteTable(con, "t", value, overwrite = TRUE, ...)
  }
  expect_error(overwrite(data.frame(a = 1i)), "Can't map")
  expect_error(overwrite(old, field.types = c(b = "INTEGER")), "`field.types`")
  expect_error(overwrite(old, temporary = NA), "`temporary`")
  expect_identical(dbReadTable(con, "t"), old)
  overwrite(data.frame(b = "x"))
  expect_identical(dbReadTable(con, "t"), data.frame(b = "x"))
})

test_that("dbWriteTable(append = TRUE) creates a missing table", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbWriteTable(con, "t", data.frame(a = 1:2), append = TRUE)
  dbWriteTable(con, "t", data.frame(a = 3L), append = TRUE)
  expect_identical(dbReadTable(con, "t"), data.frame(a = 1:3))
})

test_that("dbListFields() lists columns in order for all name forms", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbExecute(con, "CREATE TABLE \"My Table\" (b INTEGER, \"A b\" VARCHAR)")
  expect_identical(dbListFields(con, "My Table"), c("b", "A b"))
  expect_identical(
    dbListFields(con, dbQuoteIdentifier(con, "My Table")),
    c("b", "A b")
  )
  expect_identical(dbListFields(con, Id(table = "My Table")), c("b", "A b"))
  expect_error(dbListFields(con, "missing"), "Table not found")
  expect_error(dbListFields(con, c("a", "b")), "single")
  expect_error(dbListFields(con, ""), "must not be empty")
  dbDisconnect(con)
  on.exit()
  expect_error(dbListFields(con, "My Table"), "closed")
})

test_that("dbBegin() starts a transaction that others don't see", {
  con <- dbConnect(Kazam(), dbname = "kazam-test-dbBegin")
  other <- dbConnect(Kazam(), dbname = "kazam-test-dbBegin")
  on.exit({
    if (dbIsValid(con)) dbDisconnect(con)
    dbRemoveTable(other, "t", fail_if_missing = FALSE)
    dbDisconnect(other)
  })
  begun <- withVisible(dbBegin(con))
  expect_identical(begun, list(value = TRUE, visible = FALSE))
  dbWriteTable(con, "t", data.frame(a = 1L))
  expect_true(dbExistsTable(con, "t"))
  expect_false(dbExistsTable(other, "t"))
  expect_error(dbBegin(con), "already active")
  dbDisconnect(con)
  expect_false(dbExistsTable(other, "t"))
  expect_error(dbBegin(con), "closed")
})

test_that("dbCommit() makes the transaction's changes visible to others", {
  con <- dbConnect(Kazam(), dbname = "kazam-test-dbCommit")
  other <- dbConnect(Kazam(), dbname = "kazam-test-dbCommit")
  on.exit({
    if (dbIsValid(con)) {
      dbDisconnect(con)
    }
    dbRemoveTable(other, "t", fail_if_missing = FALSE)
    dbDisconnect(other)
  })
  expect_error(dbCommit(con), "No transaction is active")
  dbBegin(con)
  dbWriteTable(con, "t", data.frame(a = 1L))
  expect_false(dbExistsTable(other, "t"))
  committed <- withVisible(dbCommit(con))
  expect_identical(committed, list(value = TRUE, visible = FALSE))
  expect_identical(dbReadTable(other, "t"), data.frame(a = 1L))
  expect_error(dbCommit(con), "No transaction is active")
  dbDisconnect(con)
  expect_error(dbCommit(con), "closed")
})

test_that("dbRollback() discards the transaction's changes", {
  con <- dbConnect(Kazam(), dbname = "kazam-test-dbRollback")
  on.exit({
    if (dbIsValid(con)) {
      dbDisconnect(con)
    }
  })
  expect_error(dbRollback(con), "No transaction is active")
  dbBegin(con)
  dbWriteTable(con, "t", data.frame(a = 1L))
  rolled_back <- withVisible(dbRollback(con))
  expect_identical(rolled_back, list(value = TRUE, visible = FALSE))
  expect_false(dbExistsTable(con, "t"))
  expect_error(dbRollback(con), "No transaction is active")
  # dbWithTransaction() from DBI now works, too.
  expect_error(
    dbWithTransaction(con, {
      dbWriteTable(con, "t", data.frame(a = 1L))
      stop("oops")
    }),
    "oops"
  )
  expect_false(dbExistsTable(con, "t"))
  dbDisconnect(con)
  expect_error(dbRollback(con), "closed")
})

test_that("a failing dbWriteTable() changes nothing", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  old <- data.frame(a = 1:3)
  bad <- data.frame(a = c("1", "x"))
  types <- c(a = "INTEGER")
  dbWriteTable(con, "t", old)

  # The old table is still there.
  expect_error(
    dbWriteTable(con, "t", bad, overwrite = TRUE, field.types = types),
    "Cannot convert"
  )
  expect_identical(dbReadTable(con, "t"), old)

  # The first row of the new data is not.
  expect_error(dbWriteTable(con, "t", bad, append = TRUE), "Cannot convert")
  expect_identical(dbReadTable(con, "t"), old)

  # Nor is a new table.
  expect_error(dbWriteTable(con, "u", bad, field.types = types), "Cannot convert")
  expect_false(dbExistsTable(con, "u"))

  # No transaction is left open.
  expect_error(dbRollback(con), "No transaction")
})

test_that("dbWriteTable() rolls back if a warning ends it", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  old <- data.frame(a = 1:3)
  dbWriteTable(con, "t", old)
  dbSendQuery(con, "SELECT 1")
  # Like `options(warn = 2)`, the handler leaves dbWriteTable() at the warning.
  message <- tryCatch(
    dbWriteTable(con, "t", data.frame(b = 1), overwrite = TRUE),
    warning = conditionMessage
  )
  expect_match(message, "previous result")
  expect_error(dbRollback(con), "No transaction")
  expect_identical(dbReadTable(con, "t"), old)
})

test_that("dbWriteTable() takes part in the caller's transaction", {
  con <- dbConnect(Kazam())
  on.exit(dbDisconnect(con))
  dbBegin(con)
  dbWriteTable(con, "t", data.frame(a = 1:3))
  expect_error(
    dbWriteTable(con, "u", data.frame(a = "x"), field.types = c(a = "INTEGER")),
    "Cannot convert"
  )
  # The transaction is still the caller's to end.
  dbRollback(con)
  expect_identical(dbListTables(con), character())
})

test_that("dbSendQueryArrow() runs the query like dbSendQuery(), in its own result state", {
  # DBI's Arrow generics need nanoarrow, which is only suggested.
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_s4_class(res, "KazamResultArrow")
  expect_s3_class(res@state$statement, "kazam_statement")
  expect_identical(con@state$result, res@state)
  expect_error(
    DBI::dbSendQueryArrow(con, c("SELECT 1", "SELECT 2")),
    "single string"
  )

  # Only one result per connection, whichever kind it is.
  expect_warning(res2 <- DBI::dbSendQuery(con, "SELECT 2 AS a"), "previous")
  expect_null(res@state$statement)
  DBI::dbClearResult(res2)

  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a", params = list(1L))
  statements <- kazam_server_session(con@state$client$session)$statements
  id <- res@state$statement$id
  expect_true(exists(id, envir = statements, inherits = FALSE))
  expect_invisible(expect_true(DBI::dbClearResult(res)))
  expect_false(exists(id, envir = statements, inherits = FALSE))
  expect_null(con@state$result)
  expect_warning(DBI::dbClearResult(res), "already been cleared")
})

test_that("dbFetchArrow() returns all remaining rows as an Arrow stream", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(
    con,
    paste(
      "SELECT 1 AS i, 1.5 AS d, 'x' AS s, TRUE AS b,",
      "CAST('2020-01-01' AS DATE) AS dt, CAST('10:00:00.123456' AS TIME) AS tm,",
      "CAST('2020-01-01 10:00:00' AS TIMESTAMP) AS ts,",
      "CAST(X'0102' AS BLOB) AS bl, CAST(12345678901 AS BIGINT) AS bi"
    )
  )
  stream <- DBI::dbFetchArrow(res)
  formats <- vapply(
    nanoarrow::infer_nanoarrow_schema(stream)$children,
    function(x) x$format,
    character(1)
  )
  # BIGINT is a 64-bit integer, although the connection returns numeric.
  expect_identical(
    unname(formats),
    c("i", "g", "u", "b", "tdD", "ttu", "tsu:UTC", "z", "l")
  )
  df <- as.data.frame(stream)
  expect_identical(df$i, 1L)
  # Microseconds survive.
  expect_equal(as.numeric(df$tm), 36000.123456)
  expect_equal(as.numeric(df$bi), 12345678901)
  # Nothing is left: a second fetch returns zero rows with the same columns.
  expect_identical(dim(as.data.frame(DBI::dbFetchArrow(res))), c(0L, 9L))
  DBI::dbClearResult(res)
  expect_error(DBI::dbFetchArrow(res), "cleared")
})

test_that("dbFetchArrow() takes Arrow types from the column types, not the data", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (b BLOB, i BIGINT)")
  formats <- function(stream) {
    children <- nanoarrow::infer_nanoarrow_schema(stream)$children
    unname(vapply(children, function(x) x$format, character(1)))
  }

  # Zero rows: nothing to infer a type from.
  stream <- DBI::dbGetQueryArrow(con, "SELECT * FROM t")
  expect_identical(formats(stream), c("z", "l"))

  # Only NULL blobs.
  DBI::dbExecute(con, "INSERT INTO t VALUES (NULL, NULL)")
  stream <- DBI::dbGetQueryArrow(con, "SELECT * FROM t")
  expect_identical(formats(stream), c("z", "l"))
  df <- as.data.frame(stream)
  expect_identical(nrow(df), 1L)
  expect_null(df$b[[1]])
  expect_true(is.na(df$i))
})

test_that("dbFetchArrow() turns BIGINT values outside the int64 range into NA", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "CREATE TABLE t (i BIGINT)")
  DBI::dbAppendTable(con, "t", data.frame(i = c(1, -2^63, 2^63, -2^64)))
  stream <- suppressWarnings(DBI::dbGetQueryArrow(con, "SELECT * FROM t"))
  out <- suppressWarnings(as.data.frame(stream)$i)
  expect_equal(as.numeric(out), c(1, -2^63, NA, NA))
})

test_that("dbFetchArrow() turns infinite dates and times into NA", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  time <- as.POSIXct(c(Inf, -Inf, 1e14, 0), origin = "1970-01-01", tz = "UTC")
  date <- as.Date(c(Inf, -Inf, 1e10, 0), origin = "1970-01-01")
  res <- DBI::dbSendQueryArrow(
    con,
    "SELECT ? AS time, ? AS date, ? AS day",
    params = list(time, date, as.difftime(c(Inf, -Inf, 1e14, 0), units = "secs"))
  )
  expect_no_warning(df <- as.data.frame(DBI::dbFetchArrow(res)))
  DBI::dbClearResult(res)
  expect_equal(as.double(df$time), c(NA, NA, NA, 0))
  expect_equal(as.double(df$date), c(NA, NA, NA, 0))
  expect_equal(as.double(df$day), c(NA, NA, NA, 0))
})

test_that("a failing dbWriteTableArrow() changes nothing", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  old <- data.frame(a = 1:3)
  DBI::dbWriteTableArrow(con, "t", old)
  # The first batch is fine, the second is not.
  batch <- function(x) nanoarrow::as_nanoarrow_array(data.frame(a = x))
  bad <- nanoarrow::basic_array_stream(list(batch("1"), batch("x")))
  expect_error(DBI::dbWriteTableArrow(con, "t", bad, append = TRUE), "Cannot convert")
  expect_identical(DBI::dbReadTable(con, "t"), old)
  # The new table cannot be created, because column names ignore case.
  twice <- data.frame(b = 1L, B = 2L)
  expect_error(DBI::dbWriteTableArrow(con, "t", twice, overwrite = TRUE), "Duplicate")
  expect_identical(DBI::dbReadTable(con, "t"), old)
})

test_that("dbFetchArrowChunk() returns the next chunk as an Arrow array", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(
    con,
    "SELECT 1 AS a, CAST(2 AS BIGINT) AS b UNION ALL SELECT 3, 4 UNION ALL SELECT 5, 6"
  )
  formats <- function(array) {
    schema <- nanoarrow::infer_nanoarrow_schema(array)
    vapply(schema$children, function(x) x$format, character(1))
  }
  # A small chunk size, to see several chunks with the same schema.
  chunk <- glue_fetch_arrow_chunk(res, 2)
  expect_s3_class(chunk, "nanoarrow_array")
  expect_identical(as.data.frame(chunk)$a, c(1L, 3L))
  expect_identical(formats(chunk), c(a = "i", b = "l"))
  chunk <- glue_fetch_arrow_chunk(res, 2)
  expect_identical(as.data.frame(chunk)$a, 5L)
  # After the last row: zero rows, same schema.
  chunk <- DBI::dbFetchArrowChunk(res)
  expect_identical(dim(as.data.frame(chunk)), c(0L, 2L))
  expect_identical(formats(chunk), c(a = "i", b = "l"))
  DBI::dbClearResult(res)
  expect_error(DBI::dbFetchArrowChunk(res), "cleared")
})

test_that("dbIsValid() on an Arrow result is TRUE until it is cleared", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_true(DBI::dbIsValid(res))
  DBI::dbClearResult(res)
  expect_false(DBI::dbIsValid(res))

  # A result closed by the next query is no longer valid either.
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_warning(res2 <- DBI::dbSendQueryArrow(con, "SELECT 2 AS a"), "previous")
  expect_false(DBI::dbIsValid(res))
  expect_true(DBI::dbIsValid(res2))
  DBI::dbClearResult(res2)
})

test_that("dbHasCompleted() on an Arrow result turns TRUE once all rows are fetched", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_false(DBI::dbHasCompleted(res))
  DBI::dbFetchArrowChunk(res)
  expect_true(DBI::dbHasCompleted(res))
  DBI::dbClearResult(res)
  expect_error(DBI::dbHasCompleted(res), "cleared")
})

test_that("dbGetStatement() on an Arrow result returns the SQL until it is cleared", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetStatement(res), "SELECT 1 AS a")
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetStatement(res), "cleared")
})

test_that("dbGetRowCount() on an Arrow result counts the rows fetched as Arrow", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a UNION ALL SELECT 2 AS a")
  expect_identical(DBI::dbGetRowCount(res), 0L)
  DBI::dbFetchArrowChunk(res)
  expect_identical(DBI::dbGetRowCount(res), 2L)
  DBI::dbFetchArrowChunk(res)
  expect_identical(DBI::dbGetRowCount(res), 2L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowCount(res), "cleared")
})

test_that("dbGetRowsAffected() on an Arrow result is zero for a query", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(DBI::dbGetRowsAffected(res), 0L)
  DBI::dbFetchArrow(res)
  expect_identical(DBI::dbGetRowsAffected(res), 0L)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetRowsAffected(res), "cleared")
})

test_that("dbGetInfo() on an Arrow result describes the result", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT 1 AS a")
  expect_identical(
    DBI::dbGetInfo(res),
    list(
      statement = "SELECT 1 AS a",
      row.count = 0L,
      rows.affected = 0L,
      has.completed = FALSE
    )
  )
  DBI::dbFetchArrow(res)
  info <- DBI::dbGetInfo(res)
  expect_identical(info$row.count, 1L)
  expect_true(info$has.completed)
  DBI::dbClearResult(res)
  expect_error(DBI::dbGetInfo(res), "cleared")
})

test_that("dbBind() on an Arrow result binds data frame parameters", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a")
  expect_identical(DBI::dbBind(res, list(1:2)), res)
  expect_identical(as.data.frame(DBI::dbFetchArrow(res)), data.frame(a = 1:2))
  DBI::dbBind(res, list(3L))
  expect_identical(as.data.frame(DBI::dbFetchArrow(res)), data.frame(a = 3L))
  DBI::dbClearResult(res)
  expect_error(DBI::dbBind(res, list(1L)), "cleared")
})

test_that("dbBindArrow() on an Arrow result binds an Arrow stream", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a, ? AS b")
  params <- structure(data.frame(1:2, c("x", "y")), names = c("", ""))
  stream <- nanoarrow::as_nanoarrow_array_stream(params)
  expect_identical(DBI::dbBindArrow(res, stream), res)
  expect_identical(
    as.data.frame(DBI::dbFetchArrow(res)),
    data.frame(a = 1:2, b = c("x", "y"))
  )
  named <- nanoarrow::as_nanoarrow_array_stream(data.frame(x = 1L, y = "z"))
  expect_error(DBI::dbBindArrow(res, named), "must not be named")
  DBI::dbClearResult(res)
  stream <- nanoarrow::as_nanoarrow_array_stream(params)
  expect_error(DBI::dbBindArrow(res, stream), "cleared")
})
test_that("dbBindArrow() binds all batches of a stream, or none", {
  skip_if_not_installed("nanoarrow")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a")
  batch <- function(x) {
    nanoarrow::as_nanoarrow_array(structure(data.frame(x), names = ""))
  }
  stream <- nanoarrow::basic_array_stream(list(batch(1:2), batch(3L)))
  DBI::dbBindArrow(res, stream)
  expect_identical(as.data.frame(DBI::dbFetchArrow(res)), data.frame(a = 1:3))
  DBI::dbBindArrow(res, nanoarrow::basic_array_stream(list(batch(integer()))))
  expect_identical(
    as.data.frame(DBI::dbFetchArrow(res)),
    data.frame(a = integer())
  )
  DBI::dbClearResult(res)
})

test_that("dbBindArrow() binds dates, timestamps, and blobs with NA", {
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("blob")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS d, ? AS ts, ? AS b")
  values <- data.frame(
    d = as.Date(c("2020-01-01", NA)),
    ts = as.POSIXct(c("2020-01-01 12:34:56", NA), tz = "UTC"),
    b = blob::blob(as.raw(1:3), NULL)
  )
  params <- structure(values, names = c("", "", ""))
  stream <- nanoarrow::as_nanoarrow_array_stream(params)
  DBI::dbBindArrow(res, stream)
  out <- as.data.frame(DBI::dbFetchArrow(res))
  expect_identical(out$d, values$d)
  expect_identical(as.numeric(out$ts), as.numeric(values$ts))
  expect_identical(as.list(out$b), list(as.raw(1:3), NULL))
  DBI::dbClearResult(res)
})

test_that("dbBindArrow() binds 64-bit integers as BIGINT", {
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("bit64")
  con <- DBI::dbConnect(Kazam())
  on.exit(DBI::dbDisconnect(con))
  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a")
  params <- structure(data.frame(bit64::as.integer64(c(1, NA))), names = "")
  DBI::dbBindArrow(res, nanoarrow::as_nanoarrow_array_stream(params))
  out <- DBI::dbFetchArrow(res)
  expect_identical(
    nanoarrow::infer_nanoarrow_schema(out)$children$a$format,
    "l"
  )
  expect_identical(as.data.frame(out)$a, c(1, NA))
  big <- structure(
    data.frame(bit64::as.integer64("9007199254740993")),
    names = ""
  )
  expect_warning(
    DBI::dbBindArrow(res, nanoarrow::as_nanoarrow_array_stream(big)),
    "beyond 2\\^53"
  )
  DBI::dbClearResult(res)
})

test_that("dbBindArrow() warns once about 64-bit integers that are not exact", {
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("bit64")
  con <- DBI::dbConnect(Kazam(), bigint = "character")
  on.exit(DBI::dbDisconnect(con))
  bind <- function(res) {
    big <- data.frame(bit64::as.integer64("9007199254740993"))
    names(big) <- ""
    messages <- character()
    withCallingHandlers(
      DBI::dbBindArrow(res, nanoarrow::as_nanoarrow_array_stream(big)),
      warning = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    messages
  }
  expected <- "Values of 64-bit integers beyond 2^53 may be inexact."

  res <- DBI::dbSendQueryArrow(con, "SELECT ? AS a")
  expect_identical(bind(res), expected)
  DBI::dbClearResult(res)

  # An ordinary result accepts a stream, too, and keeps the type.
  res <- DBI::dbSendQuery(con, "SELECT ? AS a")
  expect_identical(bind(res), expected)
  expect_identical(DBI::dbFetch(res)$a, "9007199254740992")

  # Without bit64, nanoarrow converts to doubles.
  local_mocked_bindings(glue_has_bit64 = function() FALSE)
  expect_identical(bind(res), expected)
  expect_identical(DBI::dbFetch(res)$a, 2^53)
  DBI::dbClearResult(res)
})

test_that("tables written from Arrow data keep 64-bit integers as BIGINT", {
  skip_if_not_installed("nanoarrow")
  skip_if_not_installed("bit64")
  con <- DBI::dbConnect(Kazam(), bigint = "character")
  on.exit(DBI::dbDisconnect(con))
  types <- function(name) kazam_client_table_columns(con@state$client, name)$types
  value <- data.frame(
    a = bit64::as.integer64(c("9007199254740993", NA)),
    b = factor(c("x", "y"))
  )

  expect_warning(DBI::dbWriteTableArrow(con, "t", value), "beyond 2\\^53")
  expect_identical(types("t"), c("BIGINT", "VARCHAR"))
  expect_identical(
    DBI::dbReadTable(con, "t"),
    data.frame(a = c("9007199254740992", NA), b = c("x", "y"))
  )

  # All batches of a stream are appended.
  batch <- function(x) nanoarrow::as_nanoarrow_array(data.frame(a = bit64::as.integer64(x)))
  stream <- nanoarrow::basic_array_stream(list(batch(1), batch(2:3)))
  DBI::dbCreateTableArrow(con, "u", stream, temporary = TRUE)
  expect_identical(types("u"), "BIGINT")
  expect_identical(DBI::dbAppendTableArrow(con, "u", stream), 3L)
  expect_identical(DBI::dbReadTable(con, "u")$a, c("1", "2", "3"))

  # Without bit64, the column type is the same, and the warning, too.
  local_mocked_bindings(glue_has_bit64 = function() FALSE)
  expect_warning(
    DBI::dbWriteTableArrow(con, "t", value, overwrite = TRUE),
    "beyond 2\\^53"
  )
  expect_identical(types("t"), c("BIGINT", "VARCHAR"))
})
