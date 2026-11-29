#' @include Connection.R
NULL

KazamResult <- function(connection, statement, inner, is_statement) {
  # Mutable state lives in an environment:
  # all copies of a result must see that it has been cleared.
  # Objects created otherwise get their own environment from `initialize()`.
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
kazam_send <- function(conn, statement, params, is_statement, arrow = FALSE) {
  if (!is.character(statement) || length(statement) != 1L || is.na(statement)) {
    stop("`statement` must be a single string.", call. = FALSE)
  }
  store <- kazam_store(conn)

  # Only one open result set per connection:
  # an open one is cleared, with a warning.
  kazam_clear_open_result(conn, "Closing open result set, pending rows.")

  if (arrow) {
    # The store returns Arrow data natively
    inner <- DBI::dbSendQueryArrow(store, statement)
    res <- KazamResultArrow(connection = conn, statement = statement, inner = inner)
  } else {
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
  }
  conn@state$result <- res

  if (!is.null(params)) {
    # A result that can't be bound is of no use to the caller:
    # clear it, so that the next query doesn't warn about an open result set
    tryCatch(
      dbBind(res, params),
      error = function(e) {
        dbClearResult(res)
        stop(e)
      }
    )
  }
  res
}

# Clears the open result set of a connection, if any, with a warning
kazam_clear_open_result <- function(conn, message) {
  res <- conn@state$result
  if (!is.null(res) && dbIsValid(res)) {
    # Clear first, then warn:
    # a handler that ends the call at the warning must not leave the result open.
    # dbClearResult() also unlinks the result from the connection.
    dbClearResult(res)
    warning(message, call. = FALSE)
  }
  conn@state$result <- NULL
}

# Clears a result set, shared by the methods for KazamResult and KazamResultArrow
kazam_clear <- function(res) {
  if (!dbIsValid(res)) {
    warning("Result already cleared.", call. = FALSE)
    return(invisible(TRUE))
  }

  DBI::dbClearResult(res@state$inner)
  res@state$inner <- NULL
  conn_state <- res@connection@state
  if (identical(conn_state$result, res)) {
    conn_state$result <- NULL
  }
  invisible(TRUE)
}

# Returns the inner result set of a valid result, fails for an invalid one.
# Works for KazamResult and KazamResultArrow.
kazam_inner <- function(res) {
  if (!dbIsValid(res)) {
    stop("Invalid result set.", call. = FALSE)
  }
  res@state$inner
}

# Gives every new object its own state, also with a bare `new("KazamResult")`,
# and keeps the state of an object that is initialized again
setMethod("initialize", "KazamResult", function(.Object, ...) {
  kazam_fresh_state(callNextMethod(.Object, ...))
})
