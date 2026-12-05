# The Kazam client library.
#
# This file plays the part of the client library of a database,
# such as libpq for Postgres or the C API of SQLite.
# Its functions work with handles and verbs and know nothing about DBI:
# the glue in R/glue.R translates between the two worlds.
# All functions are prefixed with kazam_client_.

# Version ----------------------------------------------------------------------

# Like PQlibVersion() in libpq or sqlite3_libversion() in SQLite,
# the client reports its own version as a string,
# without talking to a server.
# The client is versioned independently of the R package that wraps it.
kazam_client_version <- function() {
  "0.0.1"
}

# Wire -------------------------------------------------------------------------

# All traffic to the server goes through this function,
# which stands in for the network connection of a real client library.
# It turns an error reply into an R error.
kazam_client_request <- function(session, request) {
  reply <- kazam_server_request(session, request)
  if (!isTRUE(reply$ok)) {
    stop(reply$message, call. = FALSE)
  }
  reply
}

# Types ------------------------------------------------------------------------

# The names of the SQL data types that the server understands,
# much like the catalog of built-in types in Postgres.
# Asking needs no connection, so a driver can map R types to SQL types
# before connecting.
kazam_client_types <- function() {
  kazam_client_request(NULL, list(op = "types"))$types
}

# Connections ------------------------------------------------------------------

# The connections that this R process has opened, keyed by session id.
# A real client holds a socket or a file handle for each connection,
# which belongs to the process that opened it.
# A handle that is saved to a file and restored, or sent to another process,
# is a copy without that socket: it is not the handle registered here.
kazam_client_sockets <- new.env(parent = emptyenv())

# Like PQconnectdb() in libpq or sqlite3_open() in SQLite,
# connecting returns a handle that later calls pass back to the client.
# The server opens a session for the connection and replies with its id,
# the only thing the client needs to remember to address the session,
# much like a socket in a real client library.
# The handle is an environment so that closing it later
# is seen by everyone who holds it.
kazam_client_connect <- function(dbname) {
  reply <- kazam_client_request(
    NULL,
    list(op = "open_session", dbname = dbname)
  )
  con <- new.env(parent = emptyenv())
  con$dbname <- dbname
  con$session <- reply$session
  class(con) <- "kazam_connection"
  assign(con$session, con, envir = kazam_client_sockets)
  con
}

# Whether this handle is the one the client opened and still holds a socket for.
# The id is checked first: looking up an empty name is an error in R,
# and asking about a handle must never fail.
kazam_client_owns <- function(con) {
  session <- con$session
  if (
    !is.character(session) ||
      length(session) != 1 ||
      is.na(session) ||
      !nzchar(session)
  ) {
    return(FALSE)
  }
  registered <- get0(session, envir = kazam_client_sockets, inherits = FALSE)
  identical(registered, con)
}

# Like PQstatus() in libpq, tells whether a connection handle can be used.
# The client first checks locally that the handle is the one it opened,
# then asks the server whether the session is still alive,
# because the server may have ended it.
kazam_client_is_open <- function(con) {
  if (!kazam_client_owns(con)) {
    return(FALSE)
  }
  kazam_client_request(con$session, list(op = "session_status"))$open
}

# Like PQfinish() in libpq or sqlite3_close() in SQLite,
# disconnecting ends the server session and releases the socket.
# Only the handle that the client opened owns the socket:
# for a copy, such as a handle restored from a file, there is nothing to close.
kazam_client_disconnect <- function(con) {
  if (!kazam_client_owns(con)) {
    return(invisible(con))
  }
  rm(list = con$session, envir = kazam_client_sockets)
  kazam_client_request(con$session, list(op = "close_session"))
  invisible(con)
}

# Like PQserverVersion() in libpq, reports the version of the server
# that a connection talks to, which may differ from the client's own version.
# The client asks the server instead of assuming that both are the same.
kazam_client_server_version <- function(con) {
  kazam_client_request(con$session, list(op = "server_version"))$version
}

# Like PQdb() in libpq, reports the name of the database
# that a connection was opened for.
# The handle remembers it, so no round trip to the server is needed.
kazam_client_dbname <- function(con) {
  con$dbname
}

# Like the ".tables" command of the sqlite3 shell,
# lists the tables that the connection sees, its temporary tables included,
# with their names as the server stores them.
# The server reads its catalog, so no SQL is needed.
kazam_client_tables <- function(con) {
  kazam_client_request(con$session, list(op = "tables"))$tables
}

# Like checking sqlite_master for a name, asks whether the connection sees
# a table, without reading it.
# The server resolves the name as statements do (regardless of case,
# temporary tables first), which a lookup in kazam_client_tables() would not.
kazam_client_table_exists <- function(con, name) {
  kazam_client_request(
    con$session,
    list(op = "table_exists", name = name)
  )$exists
}

# Like PRAGMA table_info() in SQLite, describes the columns of a table
# without reading its rows: list(names, types), in the table's order,
# with the names as the server stores them.
# The server resolves the table name as statements do,
# and replies with an error if there is no such table.
kazam_client_table_columns <- function(con, name) {
  reply <- kazam_client_request(
    con$session,
    list(op = "table_columns", name = name)
  )
  list(names = reply$names, types = reply$types)
}

# Removes a table by sending a DROP statement, which the server parses
# like any other; the client only writes the SQL, as database toolkits do
# for their "drop table" commands.
# `temporary = TRUE` removes only a temporary table, which Kazam,
# like MySQL, writes DROP TEMPORARY TABLE;
# otherwise the server resolves the name as statements do
# (regardless of case, temporary tables first).
# `fail_if_missing = FALSE` adds IF EXISTS, so a missing table is no error.
kazam_client_drop_table <- function(
  con,
  name,
  temporary = FALSE,
  fail_if_missing = TRUE
) {
  sql <- paste0(
    "DROP ",
    if (temporary) "TEMPORARY ",
    "TABLE ",
    if (!fail_if_missing) "IF EXISTS ",
    kazam_client_quote_identifier(name)
  )
  kazam_client_exec(con, sql)
}

# Like PQescapeIdentifier() in libpq, quotes a name for use in SQL:
# double quotes around it, and each double quote inside written twice.
kazam_client_quote_identifier <- function(name) {
  paste0('"', gsub('"', '""', name, fixed = TRUE), '"')
}

# Statements -------------------------------------------------------------------

# Like PQprepare() in libpq or sqlite3_prepare_v2() in SQLite,
# preparing sends the SQL to the server, which parses it and keeps it.
# The statement handle remembers the server's id for the statement,
# and how many placeholders the SQL has, so that values can be bound
# before executing.
# Like the connection handle, it is an environment,
# so that finalizing it is seen by everyone who holds it.
kazam_client_prepare <- function(con, sql) {
  if (!kazam_client_owns(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  reply <- kazam_client_request(con$session, list(op = "prepare", sql = sql))
  stmt <- new.env(parent = emptyenv())
  stmt$connection <- con
  stmt$sql <- sql
  stmt$id <- reply$statement
  stmt$n_params <- reply$n_params
  stmt$columns <- NULL
  # Nothing has been fetched yet, so the client cannot know
  # whether rows remain: only a fetch that reaches the end sets this.
  stmt$completed <- FALSE
  # Rows the server has sent so far, counted by the client as they arrive.
  stmt$row_count <- 0L
  # Rows that executing changed, as the server reports them;
  # unknown until the statement has been executed.
  stmt$rows_affected <- NA_integer_
  class(stmt) <- "kazam_statement"
  stmt
}

# Like sqlite3_bind_parameter_count() in SQLite.
kazam_client_n_params <- function(stmt) {
  stmt$n_params
}

# Like sqlite3_bind_*() in SQLite, or the parameters of PQexecPrepared() in libpq,
# binding sends values for the placeholders of a prepared statement to the server,
# which uses them the next time the statement is executed.
# `params` is a list with one typed value per placeholder:
# a list of a `type`, one of kazam_client_types(), and a `value`,
# a vector in the storage the server uses for that type,
# or for BIGINT an integer64 from the bit64 package.
# Like executemany() in DB-API drivers, each value may hold many rows:
# the server then executes the statement once per row.
kazam_client_bind <- function(stmt, params) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  # The server stores BIGINT as a double; 64-bit integers from the bit64 package
  # are converted here, exactly up to 2^53 in absolute value.
  # The client warns once for all values beyond that,
  # instead of bit64's warning for each value that it converts,
  # and only once the server has accepted the values.
  is_inexact <- vapply(
    params,
    function(param) {
      inherits(param$value, "integer64") &&
        any(abs(param$value) > 2^53, na.rm = TRUE)
    },
    logical(1)
  )
  params <- lapply(params, function(param) {
    if (inherits(param$value, "integer64")) {
      param$value <- suppressWarnings(as.double(param$value))
    }
    param
  })
  kazam_client_request(
    stmt$connection$session,
    list(op = "bind", statement = stmt$id, params = params)
  )
  if (any(is_inexact)) {
    warning(
      "Values of 64-bit integers beyond 2^53 may be inexact.",
      call. = FALSE
    )
  }
  # The result of an earlier execution is gone:
  # nothing has been fetched from the next one yet.
  stmt$columns <- NULL
  stmt$completed <- FALSE
  stmt$row_count <- 0L
  invisible(stmt)
}

# Like PQexecPrepared() in libpq or the first sqlite3_step() in SQLite,
# executing runs the statement on the server.
# For a query, the server keeps the rows and sends only a description
# of the columns, their names and types; the rows are fetched later, in chunks.
# Any other statement, such as INSERT, has no columns and no rows:
# the server reports it as complete right away,
# together with the number of rows it affected, like PQcmdTuples() in libpq.
# A statement can be executed again, for example after binding new values:
# the handle then starts over, with nothing fetched yet.
kazam_client_execute <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  reply <- kazam_client_request(
    stmt$connection$session,
    list(op = "execute", statement = stmt$id)
  )
  stmt$columns <- reply$columns
  stmt$completed <- reply$completed
  stmt$rows_affected <- reply$rows_affected
  stmt$row_count <- 0L
  invisible(stmt)
}

# Like PQgetvalue() over the rows of a cursor in libpq, or sqlite3_step()
# in a loop in SQLite, fetching asks the server for the next `n` rows
# of an executed statement; a negative `n` asks for all remaining rows.
# The reply is a chunk of rows, column by column, as the server stores them:
# a list of R vectors, together with the names and types
# that executing reported.
# The handle remembers whether the server has sent the last row.
kazam_client_fetch <- function(stmt, n) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  reply <- kazam_client_request(
    stmt$connection$session,
    list(op = "fetch", statement = stmt$id, n = n)
  )
  stmt$completed <- reply$completed
  stmt$row_count <- stmt$row_count + reply$nrow
  list(
    names = stmt$columns$names,
    types = stmt$columns$types,
    columns = reply$columns,
    nrow = reply$nrow
  )
}

# Like SQLITE_DONE from sqlite3_step() in SQLite,
# reports whether the server has sent the last row of the statement's result.
# The client answers from what the last fetch told it, without a round trip,
# so the answer is FALSE until a fetch reaches the end,
# even for a result without rows.
kazam_client_has_completed <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$completed
}

# Like a cursor's `rownumber` attribute in DB-API drivers,
# reports how many rows of the statement's result have been fetched so far.
# The client counts the rows as fetches deliver them, so no round trip is needed;
# the count starts at zero, also for statements that return no rows.
kazam_client_row_count <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$row_count
}

# Like PQcmdTuples() in libpq, sqlite3_changes() in SQLite,
# or a cursor's `rowcount` attribute in DB-API drivers,
# reports how many rows executing the statement changed.
# The server sent the number with its reply to execute, so no round trip is needed:
# zero for a query, NA for a statement that has not been executed yet.
kazam_client_rows_affected <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$rows_affected
}

# Like PQfname() and PQftype() in libpq, sqlite3_column_name() and
# sqlite3_column_decltype() in SQLite, or a cursor's `description` in DB-API drivers,
# describes the columns of an executed statement: their names and SQL types.
# Executing stored the description that the server sent with its reply,
# so no round trip is needed.
# Names come from the server as they are, including duplicates;
# the client does not change them.
kazam_client_columns <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  if (is.null(stmt$columns)) {
    stop("The statement has not been executed.", call. = FALSE)
  }
  list(names = stmt$columns$names, types = stmt$columns$types)
}

# Like sqlite3_sql() in SQLite or a cursor's `query` attribute in DB-API drivers,
# returns the SQL text the statement was prepared from.
# The handle remembers it, so no round trip is needed;
# a finalized handle refuses, as for every other verb.
kazam_client_sql <- function(stmt) {
  if (is.null(stmt$id)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$sql
}

# Like checking a cursor's `closed` attribute in a DB-API driver,
# tells whether a statement handle can still be used:
# it has not been finalized, and its connection is still open.
# A statement cannot outlive the session it was prepared in.
kazam_client_statement_is_open <- function(stmt) {
  !is.null(stmt$id) && kazam_client_is_open(stmt$connection)
}

# Like PQclear() in libpq or sqlite3_finalize() in SQLite,
# finalizing tells the server to forget the statement and its result.
# The handle can no longer be used afterwards, and finalizing it again,
# or after the connection has been closed, does nothing.
kazam_client_finalize <- function(stmt) {
  if (!is.null(stmt$id) && kazam_client_is_open(stmt$connection)) {
    kazam_client_request(
      stmt$connection$session,
      list(op = "finalize", statement = stmt$id)
    )
  }
  stmt$id <- NULL
  invisible(stmt)
}

# Like sqlite3_exec() in SQLite or PQexec() in libpq,
# runs a statement without placeholders once and forgets it,
# for statements whose only interest is their effect.
kazam_client_exec <- function(con, sql) {
  stmt <- kazam_client_prepare(con, sql)
  on.exit(kazam_client_finalize(stmt))
  kazam_client_execute(stmt)
  invisible(con)
}

# Transactions -----------------------------------------------------------------

# Like DB-API drivers and libpq, the client starts a transaction
# by sending the SQL statement BEGIN; the server keeps track of it.
# The client remembers nothing about the transaction,
# so BEGIN sent in any other way, for example by kazam_client_prepare(),
# works the same, and a second BEGIN is an error from the server.
kazam_client_begin <- function(con) {
  kazam_client_exec(con, "BEGIN")
}

# COMMIT works the same way: the server publishes the transaction's changes,
# or reports an error if no transaction is active.
kazam_client_commit <- function(con) {
  kazam_client_exec(con, "COMMIT")
}

# ROLLBACK, too: the server discards the transaction's changes,
# or reports an error if no transaction is active.
kazam_client_rollback <- function(con) {
  kazam_client_exec(con, "ROLLBACK")
}
