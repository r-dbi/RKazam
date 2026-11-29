#' @include Connection.R
NULL

KazamResult <- function(connection, statement, inner, is_statement) {
  state <- new.env(parent = emptyenv())
  # The result set of the store, `NULL` after clearing
  state$inner <- inner
  # Bookkeeping for dbGetRowCount()
  state$rows_fetched <- 0L
  # Created by dbSendStatement() (TRUE) or dbSendQuery() (FALSE)?
  state$is_statement <- is_statement

  new("KazamResult",
    connection = connection,
    statement = statement,
    state = state
  )
}

#' @rdname DBI
#' @export
setClass(
  "KazamResult",
  contains = "DBIResult",
  slots = list(
    connection = "KazamConnection",
    statement = "character",
    state = "environment"
  )
)

# Shared by dbSendQuery() and dbSendStatement()
kazam_send <- function(conn, statement, params, is_statement) {
  if (!is.character(statement) || length(statement) != 1L || is.na(statement)) {
    stop("`statement` must be a single string.", call. = FALSE)
  }
  store <- kazam_store(conn)

  # Only one open result set per connection:
  # an open one is cleared, with a warning.
  kazam_clear_open_result(conn, "Closing open result set, pending rows.")

  if (is_statement) {
    inner <- DBI::dbSendStatement(store, statement)
  } else {
    inner <- DBI::dbSendQuery(store, statement)
  }

  res <- KazamResult(
    connection = conn,
    statement = statement,
    inner = inner,
    is_statement = is_statement
  )
  conn@state$result <- res

  if (!is.null(params)) {
    dbBind(res, params)
  }
  res
}

# Clears the open result set of a connection, if any, with a warning
kazam_clear_open_result <- function(conn, message) {
  res <- conn@state$result
  if (!is.null(res) && dbIsValid(res)) {
    warning(message, call. = FALSE)
    dbClearResult(res)
  }
  conn@state$result <- NULL
}

# Returns the inner result set of a valid result, fails for an invalid one
kazam_inner <- function(res) {
  if (!dbIsValid(res)) {
    stop("Invalid result set.", call. = FALSE)
  }
  res@state$inner
}
