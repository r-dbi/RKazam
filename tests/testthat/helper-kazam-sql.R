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
