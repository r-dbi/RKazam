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
test_that("the tokenizer splits SQL into typed tokens", {
  tokens <- kazam_sql_tokenize(
    "SELECT 'it''s' AS \"a \"\"b\"\"\", 1.5e3, X'0A', ? <> $2::date;"
  )
  types <- vapply(tokens, function(t) t$type, character(1))
  values <- vapply(tokens, function(t) t$value, character(1))
  expect_identical(
    types,
    c(
      "identifier",
      "string",
      "identifier",
      "quoted",
      "symbol",
      "number",
      "symbol",
      "blob",
      "symbol",
      "param",
      "symbol",
      "param",
      "symbol",
      "identifier",
      "symbol",
      "end"
    )
  )
  expect_identical(values[[2]], "it's")
  expect_identical(values[[4]], "a \"b\"")
  expect_identical(values[[6]], "1.5e3")
  expect_identical(values[[12]], "$2")
  expect_identical(
    kazam_sql_tokenize("SELECT 'Müller'")[[2]]$value,
    "Müller"
  )
})

test_that("the tokenizer rejects unterminated text and stray characters", {
  expect_error(
    kazam_sql_tokenize("SELECT 'abc"),
    "Unterminated",
    class = "kazam_server_error"
  )
  expect_error(
    kazam_sql_tokenize("SELECT #"),
    "Syntax error",
    class = "kazam_server_error"
  )
  expect_error(
    kazam_sql_tokenize("SELECT X'0'"),
    "blob",
    class = "kazam_server_error"
  )
})

test_that("the parser builds an AST with operator precedence", {
  ast <- kazam_sql_parse("SELECT 1 + 2 * 3 AS x")
  expect_identical(ast$kind, "query")
  item <- ast$cores[[1]]$items[[1]]
  expect_identical(item$name, "x")
  expect_identical(item$expr$op, "+")
  expect_identical(item$expr$right$op, "*")

  ast <- kazam_sql_parse("SELECT a FROM t WHERE NOT a = 1 OR a IS NOT NULL")
  where <- ast$cores[[1]]$where
  expect_identical(where$op, "OR")
  expect_identical(where$left$kind, "not")
  expect_identical(where$right$kind, "is_null")
  expect_true(where$right$negate)
  expect_identical(
    ast$cores[[1]]$from,
    list(kind = "table", name = "t", alias = "t")
  )
})

test_that("the parser counts placeholders", {
  expect_identical(kazam_sql_parse("SELECT 1")$n_params, 0L)
  expect_identical(kazam_sql_parse("SELECT ?, ? + 1")$n_params, 2L)
  expect_identical(kazam_sql_parse("SELECT $2, $1")$n_params, 2L)
})

test_that("the parser reports invalid SQL", {
  expect_identical(
    kazam_test_query_error("SELLECT"),
    "Syntax error at or near \"SELLECT\""
  )
  expect_identical(
    kazam_test_query_error("SELECT 1 +"),
    "Syntax error at end of input"
  )
  expect_identical(
    kazam_test_query_error("SELECT 1 2"),
    "Syntax error at or near \"2\""
  )
  expect_identical(
    kazam_test_query_error("SELECT date('x')"),
    "Unknown function: date"
  )
  expect_identical(
    kazam_test_query_error("SELECT CAST(1 AS FOO)"),
    "Unknown type: FOO"
  )
  expect_identical(
    kazam_test_query_error("DELETE t"),
    "Syntax error at or near \"t\""
  )
})

test_that("literals have the types of the Kazam dialect", {
  rel <- kazam_test_query(
    "SELECT 1 AS i, 10000000000 AS b, 1.5 AS d, 1e3 AS e, 'x' AS s, TRUE AS t, NULL AS n, X'0102' AS r"
  )
  expect_identical(rel$names, c("i", "b", "d", "e", "s", "t", "n", "r"))
  expect_identical(
    rel$types,
    c(
      "INTEGER",
      "BIGINT",
      "DOUBLE",
      "DOUBLE",
      "VARCHAR",
      "BOOLEAN",
      "NULL",
      "BLOB"
    )
  )
  expect_identical(rel$columns[[1]], 1L)
  expect_identical(rel$columns[[2]], 1e10)
  expect_identical(rel$columns[[4]], 1000)
  expect_identical(rel$columns[[6]], TRUE)
  expect_identical(rel$columns[[8]], list(as.raw(1:2)))
})

test_that("unaliased columns are named after their SQL text", {
  rel <- kazam_test_query("SELECT 1.5, 2.5 AS a, 1 + 2, x FROM (SELECT 1 AS x)")
  expect_identical(rel$names, c("1.5", "a", "1 + 2", "x"))
  rel <- kazam_test_query("SELECT 2.5 as\"with space\",6.5 as\"\"\"\"\"\"")
  expect_identical(rel$names, c("with space", "\"\""))
})

test_that("expressions follow SQL semantics", {
  rel <- kazam_test_query(
    "SELECT -100 AS a, 7 % 3 AS b, 7 / 2 AS c, 'a' || 1 AS d, NULL AND FALSE AS e, NULL = NULL AS f, NOT (1 < 2) AS g"
  )
  expect_identical(
    rel$columns,
    list(-100L, 1L, 3.5, "a1", FALSE, NA, FALSE)
  )
  expect_identical(rel$types[1:4], c("INTEGER", "INTEGER", "DOUBLE", "VARCHAR"))
  expect_identical(kazam_test_query("SELECT 1 / 0")$columns[[1]], NA_real_)
  expect_match(kazam_test_query_error("SELECT 2147483647 + 1"), "Out of range")
})

test_that("CASE picks the first matching branch", {
  rel <- kazam_test_query(
    "SELECT CASE WHEN (1 = 2) THEN 1.5 WHEN 1 = 1 THEN 2 ELSE 3.5 END AS a, CASE 2 WHEN 1 THEN 'x' END AS b, CASE WHEN NULL THEN 1 ELSE 2 END AS c"
  )
  expect_identical(rel$columns, list(2, NA_character_, 2L))
  expect_identical(rel$types, c("DOUBLE", "VARCHAR", "INTEGER"))
})

test_that("CAST converts to every Kazam type", {
  rel <- kazam_test_query(paste(
    "SELECT CAST('2015-01-02' AS DATE) AS d,",
    "CAST('12:34:56' AS TIME) AS t,",
    "CAST('2015-10-11 12:34:56' AS TIMESTAMP) AS ts,",
    "CAST('2015-10-11 12:34:56+0100' AS TIMESTAMP) AS tz,",
    "CAST(X'0001' AS BLOB) AS b1, CAST('\\x00a' AS BLOB) AS b2,",
    "CAST(1 AS BOOLEAN) AS l1, CAST(0 AS BOOLEAN) AS l0,",
    "CAST(1.6 AS INTEGER) AS i, CAST(1 AS BIGINT) AS bi, CAST('1.5' AS DOUBLE) AS x,",
    "CAST(1.5 AS VARCHAR) AS s, '2020-12-22'::date AS dd"
  ))
  expect_identical(rel$columns[[1]], as.Date("2015-01-02"))
  expect_identical(rel$columns[[2]], as.difftime(45296, units = "secs"))
  expect_identical(
    rel$columns[[3]],
    as.POSIXct("2015-10-11 12:34:56", tz = "UTC")
  )
  expect_identical(
    rel$columns[[4]],
    as.POSIXct("2015-10-11 11:34:56", tz = "UTC")
  )
  expect_identical(rel$columns[[5]], list(as.raw(0:1)))
  expect_identical(rel$columns[[6]], list(c(as.raw(0), charToRaw("a"))))
  expect_identical(rel$columns[7:12], list(TRUE, FALSE, 2L, 1, 1.5, "1.5"))
  expect_identical(rel$columns[[13]], as.Date("2020-12-22"))
  expect_identical(
    rel$types,
    c(
      "DATE",
      "TIME",
      "TIMESTAMP",
      "TIMESTAMP",
      "BLOB",
      "BLOB",
      "BOOLEAN",
      "BOOLEAN",
      "INTEGER",
      "BIGINT",
      "DOUBLE",
      "VARCHAR",
      "DATE"
    )
  )
  expect_identical(
    kazam_test_query_error("SELECT CAST('x' AS DATE)"),
    "Cannot convert 'x' to DATE"
  )
})

test_that("current_date, current_time, and current_timestamp give the time of the query", {
  before <- Sys.time()
  rel <- kazam_test_query(
    "SELECT current_date, current_time, current_timestamp"
  )
  expect_identical(rel$types, c("DATE", "TIME", "TIMESTAMP"))
  expect_true(abs(as.numeric(rel$columns[[3]]) - as.numeric(before)) < 60)
  expect_identical(rel$columns[[1]], as.Date(rel$columns[[3]]))
})

test_that("UNION combines types and removes duplicates, ORDER BY sorts", {
  rel <- kazam_test_query(
    "SELECT NULL AS a, 1 AS id UNION SELECT CAST('2015-01-01' AS DATE) AS a, 2 AS id"
  )
  expect_identical(rel$types, c("DATE", "INTEGER"))
  expect_identical(rel$columns[[1]], as.Date(c(NA, "2015-01-01")))

  rel <- kazam_test_query("SELECT 1.5 AS a UNION SELECT 2 UNION SELECT 1.5")
  expect_identical(rel$columns[[1]], c(1.5, 2))
  rel <- kazam_test_query("SELECT 1 AS a UNION ALL SELECT 1")
  expect_identical(rel$columns[[1]], c(1L, 1L))

  rel <- kazam_test_query(
    "SELECT 1.5 AS a, 4.5 AS b UNION SELECT 2.5, 3.5 UNION SELECT NULL, 1 ORDER BY a DESC"
  )
  expect_identical(rel$columns[[1]], c(2.5, 1.5, NA))
  rel <- kazam_test_query("SELECT 2 AS a UNION SELECT 1 ORDER BY 1")
  expect_identical(rel$columns[[1]], 1:2)

  expect_match(
    kazam_test_query_error("SELECT 1 UNION SELECT 1, 2"),
    "same number"
  )
})

test_that("FROM a subquery and WHERE filter rows", {
  rel <- kazam_test_query(
    "SELECT * FROM (SELECT 1 AS a, 2 AS b) AS x WHERE (1 = 0)"
  )
  expect_identical(rel$names, c("a", "b"))
  expect_identical(rel$nrow, 0L)
  expect_identical(rel$columns, list(integer(), integer()))

  rel <- kazam_test_query(
    "SELECT x.a, b FROM (SELECT 1 AS a, 2 AS B) x WHERE NULL IS NULL"
  )
  expect_identical(rel$columns, list(1L, 2L))
})

test_that("unknown columns and tables are errors", {
  expect_identical(
    kazam_test_query_error("SELECT b FROM (SELECT 1 AS a)"),
    "Column not found: b"
  )
  expect_identical(
    kazam_test_query_error("SELECT * FROM nope"),
    "Table not found: nope"
  )
  expect_identical(
    kazam_test_query_error("SELECT ? + 1.0 AS a"),
    "No value bound to parameter $1"
  )
})

test_that("statements are prepared, executed, and finalized in a session", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session

  reply <- kazam_server_request(
    id,
    list(op = "prepare", sql = "SELECT 1.5 AS a")
  )
  expect_true(reply$ok)
  expect_identical(reply$n_params, 0L)
  statement <- reply$statement

  reply <- kazam_server_request(id, list(op = "execute", statement = statement))
  expect_true(reply$ok)
  expect_identical(reply$columns, list(names = "a", types = "DOUBLE"))
  # The result is kept on the server, as a cursor before the first row.
  session <- get(id, envir = kazam_server_sessions)
  kept <- get(statement, envir = session$statements)
  expect_identical(kept$result$columns, list(1.5))
  expect_identical(kept$position, 0L)

  expect_true(
    kazam_server_request(id, list(op = "finalize", statement = statement))$ok
  )
  expect_false(exists(statement, envir = session$statements))
  reply <- kazam_server_request(id, list(op = "execute", statement = statement))
  expect_false(reply$ok)
  expect_match(reply$message, "Unknown statement")

  kazam_server_request(id, list(op = "close_session"))
})

test_that("SQL errors become error replies", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  reply <- kazam_server_request(id, list(op = "prepare", sql = "SELLECT"))
  expect_false(reply$ok)
  expect_match(reply$message, "SELLECT")

  statement <- kazam_server_request(
    id,
    list(op = "prepare", sql = "SELECT * FROM nope")
  )$statement
  reply <- kazam_server_request(id, list(op = "execute", statement = statement))
  expect_false(reply$ok)
  expect_identical(reply$message, "Table not found: nope")
  kazam_server_request(id, list(op = "close_session"))

  reply <- kazam_server_request(id, list(op = "prepare", sql = "SELECT 1"))
  expect_false(reply$ok)
  expect_match(reply$message, "not open")
})

test_that("a column of NULLs is reported as BOOLEAN", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  statement <- kazam_server_request(
    id,
    list(op = "prepare", sql = "SELECT NULL AS a")
  )$statement
  reply <- kazam_server_request(id, list(op = "execute", statement = statement))
  expect_identical(reply$columns$types, "BOOLEAN")
  kazam_server_request(id, list(op = "close_session"))
})

test_that("fetching sends rows in chunks and advances the cursor", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  statement <- kazam_server_request(
    id,
    list(
      op = "prepare",
      sql = "SELECT 1 AS a UNION ALL SELECT 2 UNION ALL SELECT 3"
    )
  )$statement
  fetch <- function(n) {
    kazam_server_request(id, list(op = "fetch", statement = statement, n = n))
  }
  reply <- fetch(1)
  expect_false(reply$ok)
  expect_match(reply$message, "not been executed")

  kazam_server_request(id, list(op = "execute", statement = statement))
  reply <- fetch(2)
  expect_identical(reply$columns, list(c(1L, 2L)))
  expect_identical(reply$nrow, 2L)
  expect_false(reply$completed)

  reply <- fetch(-1)
  expect_identical(reply$columns, list(3L))
  expect_true(reply$completed)

  # After the last row, fetching gives zero rows of the same types.
  reply <- fetch(5)
  expect_identical(reply$columns, list(integer()))
  expect_identical(reply$nrow, 0L)

  reply <- fetch(NA)
  expect_false(reply$ok)
  kazam_server_request(id, list(op = "close_session"))
})

test_that("the cursor moves back over rows that have been sent, no further", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  prepared <- kazam_server_request(id, list(op = "prepare", sql = "SELECT 1"))
  request <- function(op, n = NULL) {
    kazam_server_request(
      id,
      list(op = op, statement = prepared$statement, n = n)
    )
  }
  expect_match(request("move_back", 0)$message, "not been executed")
  request("execute")
  expect_identical(request("fetch", -1)$columns, list(1L))
  expect_true(request("move_back", 1)$ok)
  expect_identical(request("fetch", -1)$columns, list(1L))
  for (n in list(2, -1, NA_real_, "1", c(0, 1))) {
    expect_match(request("move_back", n)$message, "Can only move back")
  }
})

test_that("ORDER BY sorts text by bytes, whatever the locale", {
  old <- Sys.getlocale("LC_COLLATE")
  on.exit(Sys.setlocale("LC_COLLATE", old))
  suppressWarnings(Sys.setlocale("LC_COLLATE", "en_US.UTF-8"))
  rel <- kazam_test_query(
    "SELECT 'b' AS x UNION SELECT 'B' UNION SELECT 'a' ORDER BY x"
  )
  expect_identical(rel$columns[[1]], c("B", "a", "b"))
})

test_that("the tokenizer skips comments", {
  expect_identical(kazam_test_query("SELECT 1--1")$columns, list(1L))
  expect_identical(kazam_test_query("SELECT 1 -- c")$columns, list(1L))
  expect_identical(
    kazam_test_query("SELECT /* a\nb */ 2 AS x /**/")$columns,
    list(2L)
  )
  expect_match(
    kazam_test_query_error("SELECT 1 /* open"),
    "Unterminated comment"
  )
})

test_that("placeholder numbers must be in range", {
  expect_identical(
    kazam_test_query_error("SELECT $99999999999"),
    "Invalid parameter number: $99999999999"
  )
  expect_identical(
    kazam_test_query_error("SELECT $0"),
    "Invalid parameter number: $0"
  )
})

test_that("a number must not run into a word, and SELECT * needs FROM", {
  expect_identical(
    kazam_test_query_error("SELECT 1e"),
    "Syntax error at or near \"1e\""
  )
  expect_identical(
    kazam_test_query_error("SELECT *"),
    "SELECT * needs a FROM clause"
  )
})

test_that("casts to whole numbers round halves away from zero", {
  rel <- kazam_test_query(
    "SELECT CAST(2.5 AS INTEGER), CAST(-1.5 AS INTEGER), CAST(-2.5 AS BIGINT), CAST(0.4 AS INTEGER)"
  )
  expect_identical(rel$columns, list(3L, -2L, -3, 0L))
})

test_that("a UNION of numbers and text gives text", {
  rel <- kazam_test_query("SELECT 1 AS a UNION SELECT 'a'")
  expect_identical(rel$types, "VARCHAR")
  expect_identical(rel$columns[[1]], c("1", "a"))
})

test_that("times are validated, and dates are written with four-digit years", {
  expect_match(
    kazam_test_query_error("SELECT CAST('25:00:00' AS TIME)"),
    "Cannot convert"
  )
  expect_match(
    kazam_test_query_error("SELECT CAST('12:60' AS TIME)"),
    "Cannot convert"
  )
  expect_match(
    kazam_test_query_error("SELECT CAST('12:00:60' AS TIME)"),
    "Cannot convert"
  )
  expect_identical(
    kazam_test_query("SELECT CAST('24:00:00' AS TIME)")$columns[[1]],
    as.difftime(86400, units = "secs")
  )
  rel <- kazam_test_query(paste(
    "SELECT CAST(CAST('0099-01-02' AS DATE) AS VARCHAR),",
    "CAST(CAST('0099-01-02 01:02:03' AS TIMESTAMP) AS VARCHAR)"
  ))
  expect_identical(rel$columns, list("0099-01-02", "0099-01-02 01:02:03"))
})

test_that("comparisons read text as a number, but UNION and CASE give text", {
  rel <- kazam_test_query("SELECT '10' > 9 AS a, '1.0' = 1 AS b, 2 < '10' AS c")
  expect_identical(rel$columns, list(TRUE, TRUE, TRUE))
  rel <- kazam_test_query("SELECT CASE WHEN TRUE THEN 1 ELSE 'a' END AS a")
  expect_identical(rel$types, "VARCHAR")
  expect_identical(rel$columns, list("1"))
})

test_that("rounding is exact near one half", {
  rel <- kazam_test_query(
    "SELECT CAST(0.49999999999999994 AS INTEGER), CAST(-0.49999999999999994 AS INTEGER), CAST(0.5 AS INTEGER)"
  )
  expect_identical(rel$columns, list(0L, 0L, 1L))
})

test_that("24 is a valid hour only for the end of the day", {
  expect_match(
    kazam_test_query_error("SELECT CAST('24:00:01' AS TIME)"),
    "Cannot convert"
  )
  expect_match(
    kazam_test_query_error("SELECT CAST('24:01' AS TIME)"),
    "Cannot convert"
  )
})
test_that("comparisons of text with numbers compare doubles", {
  rel <- kazam_test_query(
    "SELECT '1.4' = 1 AS a, '1.5' > 1 AS b, '3000000000' > 5 AS c"
  )
  expect_identical(rel$columns, list(FALSE, TRUE, TRUE))
  expect_identical(
    kazam_test_query_error("SELECT 'abc' > 9"),
    "Cannot convert 'abc' to DOUBLE"
  )
})

test_that("comparisons with NULL are NULL", {
  rel <- kazam_test_query(
    "SELECT NULL = 1 AS a, 1 < NULL AS b, NULL = 'x' AS c, NULL <> NULL AS d"
  )
  expect_identical(rel$columns, list(NA, NA, NA, NA))
})

test_that("infinite values are out of range for whole numbers", {
  expect_identical(kazam_sql_round(c(Inf, -Inf, NA, 2.5)), c(Inf, -Inf, NA, 3))
  expect_match(
    kazam_test_query_error("SELECT CAST(1e400 AS INTEGER)"),
    "Out of range"
  )
})

test_that("24:00 is the end of the day, but nothing after it", {
  expect_identical(
    kazam_test_query("SELECT CAST('24:00' AS TIME)")$columns[[1]],
    as.difftime(86400, units = "secs")
  )
  expect_match(
    kazam_test_query_error("SELECT CAST('24:00:00.5' AS TIME)"),
    "Cannot convert"
  )
})

test_that("statements other than queries parse into their own kinds", {
  ast <- kazam_sql_parse(
    "CREATE TEMPORARY TABLE \"t 1\" (a INTEGER, b varchar, c REAL)"
  )
  expect_identical(ast$kind, "create")
  expect_identical(ast$name, "t 1")
  expect_true(ast$temporary)
  expect_identical(ast$columns$types, c("INTEGER", "VARCHAR", "DOUBLE"))

  ast <- kazam_sql_parse("INSERT INTO t (a, b) VALUES (1, 'x'), (2, NULL)")
  expect_identical(ast$kind, "insert")
  expect_identical(ast$columns, c("a", "b"))
  expect_length(ast$rows, 2)

  ast <- kazam_sql_parse("UPDATE t SET b = b + 1 WHERE a = ? AND b = ?")
  expect_identical(ast$kind, "update")
  expect_identical(ast$n_params, 2L)

  expect_identical(kazam_sql_parse("DELETE FROM t")$kind, "delete")
  ast <- kazam_sql_parse("DROP TABLE IF EXISTS t;")
  expect_identical(ast$kind, "drop")
  expect_true(ast$if_exists)
})

test_that("tables are created, filled, changed, and dropped", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))

  expect_identical(
    kazam_test_run(id, "CREATE TABLE t (a INTEGER, b VARCHAR)")$rows_affected,
    0L
  )
  expect_identical(
    kazam_test_run(
      id,
      "INSERT INTO t VALUES (1, 'x'), (2, 'y'), (3, NULL)"
    )$rows_affected,
    3L
  )
  expect_identical(
    kazam_test_run(
      id,
      "UPDATE t SET a = a * 10, b = 'z' WHERE b = 'y'"
    )$rows_affected,
    1L
  )
  expect_identical(
    kazam_test_run(id, "DELETE FROM t WHERE b IS NULL")$rows_affected,
    1L
  )
  out <- kazam_test_run(id, "SELECT * FROM t ORDER BY a")
  expect_identical(out$rows_affected, 0L)
  expect_identical(out$columns, list(a = c(1L, 20L), b = c("x", "z")))

  expect_identical(kazam_test_run(id, "DELETE FROM t")$rows_affected, 2L)
  expect_identical(
    kazam_test_run(id, "SELECT a FROM t")$columns,
    list(a = integer())
  )

  kazam_test_run(id, "DROP TABLE t")
  expect_error(kazam_test_run(id, "SELECT * FROM t"), "Table not found: t")
  expect_silent(kazam_test_run(id, "DROP TABLE IF EXISTS t"))
})

test_that("inserted values are converted to the types of the columns", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))

  kazam_test_run(
    id,
    "CREATE TABLE t (b BOOLEAN, i INTEGER, d DOUBLE, s VARCHAR, dt DATE, r BLOB)"
  )
  kazam_test_run(
    id,
    "INSERT INTO t VALUES (1, 2.6, 3, 4.5, '2020-01-02', X'0102'), (0, '7', NULL, 'x', NULL, NULL)"
  )
  # Columns that are not listed get NULL.
  kazam_test_run(id, "INSERT INTO t (s, i) VALUES ('only', 8)")
  out <- kazam_test_run(id, "SELECT * FROM t")
  expect_identical(out$columns$b, c(TRUE, FALSE, NA))
  expect_identical(out$columns$i, c(3L, 7L, 8L))
  expect_identical(out$columns$d, c(3, NA, NA))
  expect_identical(out$columns$s, c("4.5", "x", "only"))
  expect_identical(out$columns$dt, as.Date(c("2020-01-02", NA, NA)))
  expect_identical(out$columns$r, list(as.raw(1:2), NULL, NULL))
  expect_identical(
    out$types,
    c("BOOLEAN", "INTEGER", "DOUBLE", "VARCHAR", "DATE", "BLOB")
  )

  expect_error(
    kazam_test_run(id, "INSERT INTO t (i) VALUES ('abc')"),
    "Cannot convert 'abc' to INTEGER"
  )
})

test_that("tables can be created from and filled with queries", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))

  expect_identical(
    kazam_test_run(
      id,
      "CREATE TABLE t AS SELECT 1.5 AS a, NULL AS b"
    )$rows_affected,
    1L
  )
  expect_identical(
    kazam_test_run(id, "INSERT INTO t SELECT a * 2, TRUE FROM t")$rows_affected,
    1L
  )
  out <- kazam_test_run(id, "SELECT * FROM t")
  expect_identical(out$columns, list(a = c(1.5, 3), b = c(NA, TRUE)))
  expect_identical(out$types, c("DOUBLE", "BOOLEAN"))
})

test_that("statements report clear errors", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))

  kazam_test_run(id, "CREATE TABLE t (a INTEGER, b INTEGER)")
  expect_error(
    kazam_test_run(id, "CREATE TABLE t (a INTEGER)"),
    "Table already exists: t"
  )
  expect_error(
    kazam_test_run(id, "CREATE TABLE u (a INTEGER, a VARCHAR)"),
    "Duplicate column name: a"
  )
  expect_error(
    kazam_test_run(id, "INSERT INTO nope VALUES (1)"),
    "Table not found: nope"
  )
  expect_error(
    kazam_test_run(id, "INSERT INTO t VALUES (1)"),
    "INSERT has 1 values but 2 target columns"
  )
  expect_error(
    kazam_test_run(id, "INSERT INTO t (a, c) VALUES (1, 2)"),
    "Column not found: c"
  )
  expect_error(
    kazam_test_run(id, "UPDATE t SET a = 1 WHERE 1"),
    "WHERE must be BOOLEAN"
  )
  expect_error(kazam_test_run(id, "DROP TABLE nope"), "Table not found: nope")
  expect_error(
    kazam_test_run(id, "CREATE TABLE u (a TEXT)"),
    "Unknown type: TEXT"
  )
})

test_that("tables are shared by a database, temporary tables are not", {
  a <- kazam_test_session("kazam-test-shared")
  b <- kazam_test_session("kazam-test-shared")
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS t")
    kazam_server_request(a, list(op = "close_session"))
    kazam_server_request(b, list(op = "close_session"))
  })

  kazam_test_run(a, "CREATE TABLE t (a INTEGER)")
  kazam_test_run(a, "INSERT INTO t VALUES (1)")
  expect_identical(kazam_test_run(b, "SELECT a FROM t")$columns, list(a = 1L))

  # A temporary table is seen only by its session,
  # where it hides the database table of the same name.
  kazam_test_run(b, "CREATE TEMPORARY TABLE t (a VARCHAR)")
  kazam_test_run(b, "INSERT INTO t VALUES ('temp')")
  expect_identical(
    kazam_test_run(b, "SELECT a FROM t")$columns,
    list(a = "temp")
  )
  expect_identical(kazam_test_run(a, "SELECT a FROM t")$columns, list(a = 1L))
  expect_error(
    kazam_test_run(a, "DROP TEMPORARY TABLE t"),
    "Table not found: t"
  )

  # Temporary tables go away with their session.
  kazam_server_request(b, list(op = "close_session"))
  b <- kazam_test_session("kazam-test-shared")
  expect_identical(kazam_test_run(b, "SELECT a FROM t")$columns, list(a = 1L))
})

test_that("executing a statement completes it without columns", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))
  statement <- kazam_server_request(
    id,
    list(op = "prepare", sql = "CREATE TABLE t (a INTEGER)")
  )$statement
  reply <- kazam_server_request(id, list(op = "execute", statement = statement))
  expect_identical(
    reply$columns,
    list(names = character(), types = character())
  )
  expect_true(reply$completed)
  expect_identical(reply$rows_affected, 0L)
  reply <- kazam_server_request(
    id,
    list(op = "fetch", statement = statement, n = -1)
  )
  expect_identical(reply$nrow, 0L)
  expect_true(reply$completed)
})

test_that("UPDATE computes new values only for the rows that WHERE keeps", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))
  kazam_test_run(id, "CREATE TABLE t (a INTEGER, s VARCHAR, d DATE)")
  kazam_test_run(
    id,
    "INSERT INTO t (a, s) VALUES (1, 'nope'), (3, '2020-01-02')"
  )
  expect_identical(
    kazam_test_run(
      id,
      "UPDATE t SET d = CAST(s AS DATE) WHERE a = 3"
    )$rows_affected,
    1L
  )
  expect_identical(
    kazam_test_run(id, "SELECT a, d FROM t ORDER BY a")$columns$d,
    as.Date(c(NA, "2020-01-02"))
  )
  expect_identical(
    kazam_test_run(
      id,
      "UPDATE t SET d = CAST(s AS DATE) WHERE a = 5"
    )$rows_affected,
    0L
  )
})

test_that("table names match regardless of case", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))
  kazam_test_run(id, "CREATE TABLE \"Mixed\" (a INTEGER)")
  kazam_test_run(id, "INSERT INTO mixed VALUES (1)")
  expect_identical(
    kazam_test_run(id, "SELECT a FROM MIXED")$columns,
    list(a = 1L)
  )
  # Names that differ only in case would be ambiguous, also when quoted.
  expect_error(
    kazam_test_run(id, "CREATE TABLE \"MIXED\" (a INTEGER)"),
    "Table already exists: MIXED"
  )
  kazam_test_run(id, "DROP TABLE mixed")
  expect_error(kazam_test_run(id, "SELECT * FROM \"Mixed\""), "Table not found")
})

test_that("column names must differ in more than case, table names must not be empty", {
  id <- kazam_test_session()
  on.exit(kazam_server_request(id, list(op = "close_session")))
  expect_error(
    kazam_test_run(id, "CREATE TABLE t (a INTEGER, \"A\" INTEGER)"),
    "Duplicate column name: A"
  )
  expect_error(
    kazam_test_run(id, "CREATE TABLE \"\" (a INTEGER)"),
    "A table name must not be empty"
  )
  expect_error(
    kazam_test_run(id, "SELECT * FROM \"\""),
    "A table name must not be empty"
  )
})

test_that("a temporary table shadows a shared one whose name differs only in case", {
  a <- kazam_test_session("kazam-test-shadow")
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS foo")
    kazam_server_request(a, list(op = "close_session"))
  })
  kazam_test_run(a, "CREATE TABLE foo (a VARCHAR)")
  kazam_test_run(a, "INSERT INTO foo VALUES ('shared')")
  kazam_test_run(a, "CREATE TEMPORARY TABLE \"Foo\" (a VARCHAR)")
  kazam_test_run(a, "INSERT INTO \"Foo\" VALUES ('temp')")

  # Names are case-insensitive, and temporary tables are searched first,
  # so even the exact name of the shared table finds the temporary one.
  expect_identical(
    kazam_test_run(a, "SELECT a FROM \"foo\"")$columns,
    list(a = "temp")
  )
  expect_identical(
    kazam_test_run(a, "SELECT a FROM FOO")$columns,
    list(a = "temp")
  )
  kazam_test_run(a, "DROP TABLE foo")
  expect_identical(
    kazam_test_run(a, "SELECT a FROM foo")$columns,
    list(a = "shared")
  )
})

test_that("a bound batch runs the statement once per row", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  on.exit(kazam_server_request(id, list(op = "close_session")))
  request <- function(...) kazam_server_request(id, list(...))
  prepare <- function(sql) request(op = "prepare", sql = sql)$statement

  query <- prepare("SELECT ? + 1 AS a, $2 AS b")
  reply <- request(
    op = "bind",
    statement = query,
    params = list(
      list(type = "INTEGER", value = 1:3),
      list(type = "VARCHAR", value = c("x", NA, "z"))
    )
  )
  expect_true(reply$ok)
  reply <- request(op = "execute", statement = query)
  expect_identical(
    reply$columns,
    list(names = c("a", "b"), types = c("INTEGER", "VARCHAR"))
  )
  reply <- request(op = "fetch", statement = query, n = -1)
  expect_identical(reply$columns, list(2:4, c("x", NA, "z")))

  # An empty batch gives no rows, but the columns of the result.
  request(
    op = "bind",
    statement = query,
    params = list(
      list(type = "INTEGER", value = integer()),
      list(type = "VARCHAR", value = character())
    )
  )
  reply <- request(op = "execute", statement = query)
  expect_identical(reply$columns$names, c("a", "b"))
  expect_identical(request(op = "fetch", statement = query, n = -1)$nrow, 0L)

  # Rows affected add up.
  request(op = "execute", statement = prepare("CREATE TABLE t (a INTEGER)"))
  insert <- prepare("INSERT INTO t VALUES (?)")
  request(
    op = "bind",
    statement = insert,
    params = list(list(type = "INTEGER", value = c(1L, NA, 3L)))
  )
  expect_identical(
    request(op = "execute", statement = insert)$rows_affected,
    3L
  )
})

test_that("binding checks the number, types, and lengths of values", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  on.exit(kazam_server_request(id, list(op = "close_session")))
  request <- function(...) kazam_server_request(id, list(...))
  statement <- request(op = "prepare", sql = "SELECT ?, ?")$statement
  bind <- function(params) {
    request(op = "bind", statement = statement, params = params)
  }

  reply <- bind(list(list(type = "INTEGER", value = 1L)))
  expect_false(reply$ok)
  expect_match(reply$message, "needs 2 values, not 1")
  reply <- bind(list(
    list(type = "INTEGER", value = 1L),
    list(type = "FANCY", value = 1L)
  ))
  expect_match(reply$message, "known type")
  reply <- bind(list(
    list(type = "INTEGER", value = 1L),
    list(type = "INTEGER", value = 1:2)
  ))
  expect_match(reply$message, "same length")

  # Binding forgets the previous result.
  bind(list(
    list(type = "INTEGER", value = 1L),
    list(type = "INTEGER", value = 2L)
  ))
  request(op = "execute", statement = statement)
  bind(list(
    list(type = "INTEGER", value = 1L),
    list(type = "INTEGER", value = 2L)
  ))
  reply <- request(op = "fetch", statement = statement, n = -1)
  expect_match(reply$message, "not been executed")
})

test_that("BOOLEAN meets numbers as 0 or 1", {
  expect_identical(kazam_sql_common_type("BOOLEAN", "INTEGER"), "INTEGER")
  expect_identical(kazam_sql_common_type("DOUBLE", "BOOLEAN"), "DOUBLE")
  expect_identical(
    kazam_test_query("SELECT TRUE = 1 AS a, FALSE < 0.5 AS b")$columns,
    list(TRUE, TRUE)
  )
})

test_that("the results of a batch are stacked with common column types", {
  id <- kazam_server_request(
    NULL,
    list(op = "open_session", dbname = ":memory:")
  )$session
  on.exit(kazam_server_request(id, list(op = "close_session")))
  request <- function(...) kazam_server_request(id, list(...))
  statement <- request(
    op = "prepare",
    sql = "SELECT CASE WHEN ? THEN 1 ELSE NULL END AS a"
  )$statement
  request(
    op = "bind",
    statement = statement,
    params = list(list(type = "BOOLEAN", value = c(FALSE, TRUE)))
  )
  reply <- request(op = "execute", statement = statement)
  expect_identical(reply$columns$types, "INTEGER")
  reply <- request(op = "fetch", statement = statement, n = -1)
  expect_identical(reply$columns, list(c(NA, 1L)))
})

test_that("server op tables lists temporary and shared tables as stored", {
  a <- kazam_test_session("kazam-test-tables")
  b <- kazam_test_session("kazam-test-tables")
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS \"Shared\"")
    kazam_server_request(a, list(op = "close_session"))
    kazam_server_request(b, list(op = "close_session"))
  })
  tables <- function(session) {
    kazam_server_request(session, list(op = "tables"))$tables
  }
  expect_identical(tables(a), character())

  kazam_test_run(a, "CREATE TABLE \"Shared\" (a INTEGER)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE temp (a INTEGER)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE \"Shared\" (a INTEGER)")
  # A temporary table hiding a shared one of the same name is listed once,
  # and other sessions see only the shared tables.
  expect_setequal(tables(a), c("Shared", "temp"))
  expect_identical(tables(b), "Shared")

  # Names are case-insensitive: a temporary table also hides a shared one
  # whose name differs only in case, and only the reachable one is listed.
  kazam_test_run(a, "DROP TABLE \"Shared\"")
  kazam_test_run(a, "CREATE TEMPORARY TABLE \"shared\" (a INTEGER)")
  expect_setequal(tables(a), c("shared", "temp"))
  expect_identical(tables(b), "Shared")

  reply <- kazam_server_request("session-0", list(op = "tables"))
  expect_false(reply$ok)
  expect_match(reply$message, "not open")
})

test_that("server op table_exists resolves names like statements do", {
  a <- kazam_test_session("kazam-test-table-exists")
  b <- kazam_test_session("kazam-test-table-exists")
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS shared")
    kazam_server_request(a, list(op = "close_session"))
    kazam_server_request(b, list(op = "close_session"))
  })
  exists <- function(session, name) {
    kazam_server_request(session, list(op = "table_exists", name = name))$exists
  }
  expect_false(exists(a, "shared"))

  kazam_test_run(a, "CREATE TABLE shared (a INTEGER)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE temp (a INTEGER)")
  # Names match regardless of case; temporary tables are private.
  expect_true(exists(a, "SHARED"))
  expect_true(exists(b, "shared"))
  expect_true(exists(a, "Temp"))
  expect_false(exists(b, "temp"))

  reply <- kazam_server_request(a, list(op = "table_exists", name = NA))
  expect_false(reply$ok)
  reply <- kazam_server_request("session-0", list(op = "table_exists", name = "t"))
  expect_match(reply$message, "not open")
})

test_that("server op table_columns describes a table without reading it", {
  a <- kazam_test_session("kazam-test-table-columns")
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS shared")
    kazam_server_request(a, list(op = "close_session"))
  })
  columns <- function(name) {
    kazam_server_request(a, list(op = "table_columns", name = name))
  }
  kazam_test_run(a, "CREATE TABLE shared (b VARCHAR, a INTEGER)")
  # Names as stored and in order; the table name matches regardless of case.
  reply <- columns("SHARED")
  expect_true(reply$ok)
  expect_identical(reply$names, c("b", "a"))
  expect_identical(reply$types, c("VARCHAR", "INTEGER"))

  reply <- columns("missing")
  expect_false(reply$ok)
  expect_match(reply$message, "Table not found: missing")
  expect_false(columns(NA)$ok)
})

test_that("BEGIN parses, with or without TRANSACTION", {
  expect_identical(kazam_sql_parse("BEGIN")$kind, "begin")
  expect_identical(kazam_sql_parse("begin transaction;")$kind, "begin")
  expect_error(kazam_sql_parse("BEGIN WORK"), "Syntax error")
})

test_that("BEGIN gives the session a private working copy of the tables", {
  dbname <- "kazam-test-begin"
  a <- kazam_test_session(dbname)
  b <- kazam_test_session(dbname)
  on.exit({
    kazam_server_request(a, list(op = "close_session"))
    kazam_test_run(b, "DROP TABLE IF EXISTS shared")
    kazam_test_run(b, "DROP TABLE IF EXISTS created")
    kazam_server_request(b, list(op = "close_session"))
  })
  kazam_test_run(a, "CREATE TABLE shared (a INTEGER)")
  kazam_test_run(a, "INSERT INTO shared VALUES (1)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE temp (a INTEGER)")

  expect_identical(kazam_test_run(a, "BEGIN")$rows_affected, 0L)
  kazam_test_run(a, "INSERT INTO shared VALUES (2)")
  kazam_test_run(a, "INSERT INTO temp VALUES (3)")
  kazam_test_run(a, "CREATE TABLE created (a INTEGER)")

  # The session sees its own changes ...
  expect_identical(kazam_test_run(a, "SELECT a FROM shared")$columns$a, 1:2)
  expect_identical(kazam_test_run(a, "SELECT a FROM temp")$columns$a, 3L)
  # ... other sessions don't,
  expect_identical(kazam_test_run(b, "SELECT a FROM shared")$columns$a, 1L)
  expect_error(kazam_test_run(b, "SELECT a FROM created"), "Table not found")
  # and the originals are kept unchanged for a later ROLLBACK.
  session <- kazam_server_session(a)
  expect_identical(session$database$tables$shared$columns[[1]], 1L)
  expect_identical(session$temp_tables$temp$nrow, 0L)
  expect_false(exists("created", envir = session$database$tables))

  # Changes of other sessions are not seen either (snapshot isolation).
  kazam_test_run(b, "INSERT INTO shared VALUES (4)")
  expect_identical(kazam_test_run(a, "SELECT a FROM shared")$columns$a, 1:2)

  # Transactions do not nest.
  expect_error(kazam_test_run(a, "BEGIN"), "already active")

  # Closing the session drops the transaction.
  kazam_server_request(a, list(op = "close_session"))
  expect_identical(
    kazam_test_run(b, "SELECT a FROM shared")$columns$a,
    c(1L, 4L)
  )
  expect_error(kazam_test_run(b, "SELECT a FROM created"), "Table not found")
})

test_that("COMMIT parses, with or without TRANSACTION", {
  expect_identical(kazam_sql_parse("COMMIT")$kind, "commit")
  expect_identical(kazam_sql_parse("commit transaction;")$kind, "commit")
  expect_error(kazam_sql_parse("COMMIT WORK"), "Syntax error")
})

test_that("COMMIT publishes the changes of the transaction", {
  dbname <- "kazam-test-commit"
  a <- kazam_test_session(dbname)
  b <- kazam_test_session(dbname)
  on.exit({
    kazam_server_request(a, list(op = "close_session"))
    for (name in c("changed", "untouched", "dropped", "created")) {
      kazam_test_run(b, paste("DROP TABLE IF EXISTS", name))
    }
    kazam_server_request(b, list(op = "close_session"))
  })
  expect_error(kazam_test_run(a, "COMMIT"), "No transaction is active")

  kazam_test_run(a, "CREATE TABLE changed (a INTEGER)")
  kazam_test_run(a, "CREATE TABLE untouched (a INTEGER)")
  kazam_test_run(a, "CREATE TABLE dropped (a INTEGER)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE temp (a INTEGER)")

  kazam_test_run(a, "BEGIN")
  kazam_test_run(a, "INSERT INTO changed VALUES (1)")
  kazam_test_run(a, "DROP TABLE dropped")
  kazam_test_run(a, "CREATE TABLE created (a INTEGER)")
  kazam_test_run(a, "INSERT INTO temp VALUES (2)")
  # Meanwhile, another session changes tables, too.
  kazam_test_run(b, "INSERT INTO changed VALUES (3)")
  kazam_test_run(b, "INSERT INTO untouched VALUES (4)")

  expect_identical(kazam_test_run(a, "COMMIT")$rows_affected, 0L)
  expect_null(kazam_server_session(a)$transaction)
  # The last commit wins for a table that the transaction changed,
  expect_identical(kazam_test_run(b, "SELECT a FROM changed")$columns$a, 1L)
  # tables it did not touch keep the other session's changes,
  expect_identical(kazam_test_run(b, "SELECT a FROM untouched")$columns$a, 4L)
  # and dropped and created tables are published.
  expect_error(kazam_test_run(b, "SELECT a FROM dropped"), "Table not found")
  expect_identical(
    kazam_test_run(b, "SELECT a FROM created")$columns$a,
    integer()
  )
  expect_identical(kazam_test_run(a, "SELECT a FROM temp")$columns$a, 2L)

  # The transaction is over.
  expect_error(kazam_test_run(a, "COMMIT TRANSACTION"), "No transaction")
})

test_that("COMMIT matches table names regardless of case", {
  dbname <- "kazam-test-commit-case"
  a <- kazam_test_session(dbname)
  b <- kazam_test_session(dbname)
  on.exit({
    kazam_server_request(a, list(op = "close_session"))
    kazam_test_run(b, "DROP TABLE IF EXISTS x")
    kazam_test_run(b, "DROP TABLE IF EXISTS y")
    kazam_server_request(b, list(op = "close_session"))
  })
  kazam_test_run(a, "CREATE TABLE y (a INTEGER)")
  kazam_test_run(a, "BEGIN")
  kazam_test_run(a, "CREATE TABLE X (a INTEGER)")
  kazam_test_run(a, "DROP TABLE y")
  # Meanwhile, another session creates "x" and recreates "Y".
  kazam_test_run(b, "CREATE TABLE x (b INTEGER)")
  kazam_test_run(b, "DROP TABLE y")
  kazam_test_run(b, "CREATE TABLE Y (b INTEGER)")
  kazam_test_run(a, "COMMIT")
  # "X" replaces "x" instead of standing next to it, and "Y" is dropped.
  expect_identical(
    kazam_server_request(b, list(op = "tables"))$tables,
    "X"
  )
})

test_that("COMMIT keeps a table dropped and recreated with another case", {
  dbname <- "kazam-test-commit-recreate"
  a <- kazam_test_session(dbname)
  on.exit({
    kazam_test_run(a, "DROP TABLE IF EXISTS y")
    kazam_server_request(a, list(op = "close_session"))
  })
  kazam_test_run(a, "CREATE TABLE y (a INTEGER)")
  kazam_test_run(a, "BEGIN")
  kazam_test_run(a, "DROP TABLE y")
  kazam_test_run(a, "CREATE TABLE Y (b INTEGER)")
  kazam_test_run(a, "COMMIT")
  expect_identical(
    kazam_server_request(a, list(op = "tables"))$tables,
    "Y"
  )
  expect_identical(kazam_test_run(a, "SELECT b FROM y")$columns$b, integer())
})

test_that("ROLLBACK parses, with or without TRANSACTION", {
  expect_identical(kazam_sql_parse("ROLLBACK")$kind, "rollback")
  expect_identical(kazam_sql_parse("rollback transaction;")$kind, "rollback")
  expect_error(kazam_sql_parse("ROLLBACK WORK"), "Syntax error")
})

test_that("ROLLBACK discards the changes of the transaction", {
  dbname <- "kazam-test-rollback"
  a <- kazam_test_session(dbname)
  on.exit({
    for (name in c("changed", "dropped", "created")) {
      kazam_test_run(a, paste("DROP TABLE IF EXISTS", name))
    }
    kazam_server_request(a, list(op = "close_session"))
  })
  expect_error(kazam_test_run(a, "ROLLBACK"), "No transaction is active")

  kazam_test_run(a, "CREATE TABLE changed (a INTEGER)")
  kazam_test_run(a, "CREATE TABLE dropped (a INTEGER)")
  kazam_test_run(a, "CREATE TEMPORARY TABLE temp (a INTEGER)")

  kazam_test_run(a, "BEGIN")
  kazam_test_run(a, "INSERT INTO changed VALUES (1)")
  kazam_test_run(a, "DROP TABLE dropped")
  kazam_test_run(a, "CREATE TABLE created (a INTEGER)")
  kazam_test_run(a, "INSERT INTO temp VALUES (2)")
  expect_identical(kazam_test_run(a, "ROLLBACK")$rows_affected, 0L)
  expect_null(kazam_server_session(a)$transaction)

  expect_identical(
    kazam_test_run(a, "SELECT a FROM changed")$columns$a,
    integer()
  )
  expect_identical(
    kazam_test_run(a, "SELECT a FROM dropped")$columns$a,
    integer()
  )
  expect_error(kazam_test_run(a, "SELECT a FROM created"), "Table not found")
  expect_identical(kazam_test_run(a, "SELECT a FROM temp")$columns$a, integer())

  # The transaction is over.
  expect_error(kazam_test_run(a, "ROLLBACK TRANSACTION"), "No transaction")
})
