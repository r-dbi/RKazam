# Evaluates a query with the server's SQL engine, without a session,
# and returns the resulting relation (names, types, columns, nrow).
kazam_test_query <- function(sql, params = NULL) {
  ast <- kazam_sql_parse(sql)
  kazam_sql_eval_query(
    ast,
    list(session = NULL, params = params, now = Sys.time())
  )
}

# The message of the server error that evaluating a query signals.
kazam_test_query_error <- function(sql) {
  tryCatch(
    {
      kazam_test_query(sql)
      NULL
    },
    kazam_server_error = conditionMessage
  )
}

# Opens a server session, by default on a private database.
kazam_test_session <- function(dbname = ":memory:") {
  kazam_server_request(NULL, list(op = "open_session", dbname = dbname))$session
}

# Prepares, executes, fetches, and finalizes a statement in a session.
# Returns the rows affected and the result, with named columns;
# an error reply becomes an R error.
kazam_test_run <- function(session, sql) {
  check <- function(reply) {
    if (!isTRUE(reply$ok)) {
      stop(reply$message, call. = FALSE)
    }
    reply
  }
  statement <- check(
    kazam_server_request(session, list(op = "prepare", sql = sql))
  )$statement
  on.exit(
    kazam_server_request(session, list(op = "finalize", statement = statement))
  )
  executed <- check(
    kazam_server_request(session, list(op = "execute", statement = statement))
  )
  fetched <- check(
    kazam_server_request(
      session,
      list(op = "fetch", statement = statement, n = -1)
    )
  )
  list(
    rows_affected = executed$rows_affected,
    types = executed$columns$types,
    columns = stats::setNames(fetched$columns, executed$columns$names)
  )
}
