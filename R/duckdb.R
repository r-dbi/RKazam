# The duckdb client.
#
# This file offers the same API as the Kazam client in R/kazam-client.R,
# with the same verbs, arguments, and return values,
# but works by wrapping the duckdb package instead of talking to the Kazam server.
# The glue in R/glue.R calls these functions for connections opened with
# `dbConnect(Kazam(), engine = "duckdb")`, see glue_call().
# duckdb plays the part of the native library that a real back end wraps:
# its DBI methods are used here as that library's C API would be.
# All functions are prefixed with duckdb_client_.
# The verbs are converted one DBI method at a time:
# glue functions that still call the Kazam client skip for duckdb connections.

# Connections ------------------------------------------------------------------

# The named databases that this R process has opened, keyed by name.
# Like the Kazam server's registry, a named database lives in memory
# for the lifetime of the process and is shared by all connections to it.
# duckdb shuts an in-memory database down when its last connection closes,
# so the registry keeps one connection of its own open to each named database.
duckdb_client_databases <- new.env(parent = emptyenv())

# Like kazam_client_connect(), connecting returns a handle that later calls
# pass back to the client: an environment, so that closing it later
# is seen by everyone who holds it.
# ":memory:" gives a private database, a fresh in-memory duckdb instance
# that is gone when the connection closes;
# any other name connects to the shared database of that name.
duckdb_client_connect <- function(dbname) {
  private <- identical(dbname, ":memory:")
  if (private) {
    driver <- duckdb_client_driver()
  } else {
    database <- get0(dbname, envir = duckdb_client_databases, inherits = FALSE)
    if (is.null(database)) {
      driver <- duckdb_client_driver()
      database <- list(driver = driver, keeper = DBI::dbConnect(driver))
      assign(dbname, database, envir = duckdb_client_databases)
    }
    driver <- database$driver
  }

  con <- new.env(parent = emptyenv())
  con$dbname <- dbname
  con$private <- private
  con$connection <- DBI::dbConnect(driver, bigint = duckdb_client_bigint())
  class(con) <- "duckdb_client_connection"
  con
}

# Closes the connections that keep the named databases alive,
# which shuts their duckdb instances down.
# Called when the package is unloaded, so that no instance outlives the code
# that knows about it.
duckdb_client_close_databases <- function() {
  # all.names: a database may be named like a hidden file, e.g. ".cache".
  for (name in ls(duckdb_client_databases, all.names = TRUE)) {
    keeper <- get(name, envir = duckdb_client_databases)$keeper
    # Unloading must not fail, so a database that cannot be shut down
    # (e.g. because duckdb itself is already unloaded) is only forgotten.
    tryCatch(
      if (DBI::dbIsValid(keeper)) {
        DBI::dbDisconnect(keeper, shutdown = TRUE)
      },
      error = function(e) NULL
    )
    rm(list = name, envir = duckdb_client_databases)
  }
}

.onUnload <- function(libpath) {
  duckdb_client_close_databases()
}

# A new in-memory duckdb instance.
# `shared_home = FALSE` keeps duckdb from storing extensions and secrets
# in the user's home directory, which a test run must not touch.
# `shared_home` exists since duckdb 1.5.5; DESCRIPTION asks for 2.0.0,
# the oldest release with which all tests pass.
duckdb_client_driver <- function() {
  duckdb::duckdb(shared_home = FALSE)
}

# How duckdb returns 64-bit integers to R: exactly, as integer64,
# if the suggested bit64 package is installed, otherwise as doubles,
# which are exact only up to 2^53. The glue converts them as asked.
# Without bit64, a BIGINT column cannot be told from a DOUBLE one
# and is reported as DOUBLE, see duckdb_client_column_type().
duckdb_client_bigint <- function() {
  if (requireNamespace("bit64", quietly = TRUE)) "integer64" else "numeric"
}

# Runs `code`, which calls duckdb, and turns duckdb's errors into errors
# that look like the Kazam client's: only the message of the database,
# without the R call and without the lines that tell where in duckdb's
# R bindings the error was raised ("Context:") and its "Error type:".
# The new error is a plain simpleError, like the Kazam client's, on purpose:
# the class "duckdb_error" would tell which engine is behind the connection.
duckdb_client_rethrow <- function(code) {
  tryCatch(code, duckdb_error = function(e) {
    lines <- strsplit(conditionMessage(e), "\n")[[1]]
    lines <- lines[!grepl("^\\S* ?(Context|Error type): ", lines)]
    stop(paste(lines, collapse = "\n"), call. = FALSE)
  })
}

# Like kazam_client_is_open(), tells whether a connection handle can be used.
# duckdb knows whether its connection is still alive: it is not after closing,
# nor in a handle that is saved to a file and restored,
# whose pointer to the native connection is lost on the way.
duckdb_client_is_open <- function(con) {
  !is.null(con$connection) && DBI::dbIsValid(con$connection)
}

# Like kazam_client_disconnect(), closes the connection.
# A private database is shut down with it: recent versions of duckdb
# do that by themselves with the last connection, older ones need to be asked.
# A named database stays open, see duckdb_client_databases.
# A handle that is not open, such as a restored copy, has nothing to close.
duckdb_client_disconnect <- function(con) {
  if (duckdb_client_is_open(con)) {
    DBI::dbDisconnect(con$connection, shutdown = con$private)
  }
  con$connection <- NULL
  invisible(con)
}

# Like kazam_client_version(), the client reports its own version
# without a connection: the version of the duckdb package,
# which bundles the duckdb library it wraps.
duckdb_client_version <- function() {
  as.character(utils::packageVersion("duckdb"))
}

# Like kazam_client_server_version(), reports the version of the database
# that a connection talks to: the version of the duckdb library.
duckdb_client_server_version <- function(con) {
  DBI::dbGetInfo(con$connection)$db.version
}

# Like kazam_client_dbname(), reports the name of the database
# that a connection was opened for, as remembered by the handle.
duckdb_client_dbname <- function(con) {
  con$dbname
}

# Types ------------------------------------------------------------------------

# What the duckdb client remembers for the whole process.
duckdb_client_cache <- new.env(parent = emptyenv())

# Like kazam_client_types(), the names of the SQL data types
# that the database understands, from duckdb's catalog of types.
# Asking needs no connection, as for the Kazam client:
# a private instance answers, once per process, because
# the types are those of the duckdb library and do not change.
# duckdb lists the names in lower case, the Kazam client in upper case.
duckdb_client_types <- function() {
  if (is.null(duckdb_client_cache$types)) {
    con <- DBI::dbConnect(duckdb_client_driver())
    on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
    sql <- "SELECT DISTINCT type_name FROM duckdb_types() ORDER BY type_name"
    duckdb_client_cache$types <- toupper(DBI::dbGetQuery(con, sql)$type_name)
  }
  duckdb_client_cache$types
}

# Catalog ----------------------------------------------------------------------

# duckdb matches identifiers regardless of case for ASCII letters only:
# "Ab" and "aB" name the same table, "É" and "é" two different ones.
# The client folds names the same way, independent of the locale,
# unlike tolower(), which in a UTF-8 locale also folds "É" to "é".
duckdb_client_fold_case <- function(x) {
  chartr(
    "ABCDEFGHIJKLMNOPQRSTUVWXYZ",
    "abcdefghijklmnopqrstuvwxyz",
    x
  )
}

# The same folding as an SQL expression, for names in duckdb's catalog:
# SQL's lower() would also fold "É" to "é".
# The folded name is turned into bytes (a BLOB), which compare byte by byte:
# strings would compare under `SET default_collation`, and 'nocase'
# would fold all case again, in `=` as in list_contains().
duckdb_client_fold_case_sql <- function(x) {
  paste0(
    "encode(translate(",
    x,
    ", 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz'))"
  )
}

# The schemas of a search path (a list of names from current_schemas()),
# folded for comparison with a folded schema name: duckdb resolves
# schema names regardless of ASCII case too, so `SET search_path = 'S'`
# searches the schema "s".
duckdb_client_fold_schemas_sql <- function(schemas) {
  paste0(
    "list_transform(",
    schemas,
    ", lambda s: ",
    duckdb_client_fold_case_sql("s"),
    ")"
  )
}

# Like kazam_client_tables(), the names of the tables that the connection sees,
# its temporary tables first, with their names as duckdb stores them.
# duckdb's catalog functions duckdb_tables() and duckdb_views() also list
# duckdb's internal objects, those of other attached databases,
# and those of schemas that a bare name does not search:
# only temporary objects (which live in the schema "main" of the database
# "temp") and those of the schemas of the current database that are
# on the search path are kept.
# current_schemas(true) gives those schemas, among them always "main",
# which duckdb searches after the schemas of `SET schema` or `SET search_path`.
# It gives schema names only, so a search path entry that names a schema
# of another database is taken as a schema of the current one.
# Schema names are compared regardless of ASCII case, as duckdb does.
# The Kazam server has no views, but duckdb lists them,
# as the DBI specification of dbListTables() requires.
duckdb_client_tables <- function(con) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  visible <- paste(
    "WHERE NOT internal AND (",
    "(temporary AND schema_name = 'main') OR",
    "(database_name = current_database()",
    "AND list_contains(",
    duckdb_client_fold_schemas_sql("current_schemas(true)"),
    ",",
    duckdb_client_fold_case_sql("schema_name"),
    "))",
    ")"
  )
  sql <- paste(
    "SELECT table_name AS name, temporary FROM duckdb_tables()",
    visible,
    "UNION ALL",
    "SELECT view_name AS name, temporary FROM duckdb_views()",
    visible
  )
  objects <- duckdb_client_rethrow(DBI::dbGetQuery(con$connection, sql))
  # Sorted per scope in R, as the Kazam server's ls() sorts its tables,
  # so that both engines list the same tables in the same order.
  names <- c(
    sort(objects$name[objects$temporary]),
    sort(objects$name[!objects$temporary])
  )
  # A temporary table or view hides a table of the same name
  # (regardless of ASCII case), as in the Kazam server:
  # the name finds the temporary one.
  # Tables of the same name in several schemas on the search path
  # are listed once, under one of their spellings; any of them finds the table.
  names[!duplicated(duckdb_client_fold_case(names))]
}

# Like kazam_client_table_exists(), whether the connection sees a table
# of that name, without reading it.
# Names are matched regardless of ASCII case, as duckdb does:
# a name exists if a statement could reach it by that name.
# The client asks the same catalog query as duckdb_client_tables(),
# so both always agree on which tables the connection sees:
# views count as tables, and so do the tables of the schemas on duckdb's
# search path; tables of other schemas or databases do not.
# Whether a temporary table hides another one does not matter here:
# the name exists either way.
duckdb_client_table_exists <- function(con, name) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("A table name must be a single string.", call. = FALSE)
  }
  duckdb_client_fold_case(name) %in%
    duckdb_client_fold_case(duckdb_client_tables(con))
}

# Like kazam_client_table_columns(), describes the columns of a table
# without reading its rows: list(names, types), in the table's order,
# with the names as duckdb stores them.
# The client reads duckdb's catalog of columns, duckdb_columns(),
# with the name bound as a parameter, and keeps only the objects that
# duckdb_client_tables() lists: temporary ones (schema "main" of the database
# "temp") and those of the schemas of the current database on the search path.
# Views are in the catalog too.
# A statement such as DESCRIBE would also accept names that are not tables,
# e.g. a file name ("data.csv") or URL that duckdb would read,
# a table function, or a system view such as "pg_class".
# Names match regardless of ASCII case only, as duckdb resolves them
# (see duckdb_client_fold_case()): SQL's lower() would also fold "É" to "é".
# Among several tables of that name, the temporary one
# comes first, then the schemas in the order of the search path
# (schema names also regardless of ASCII case),
# as duckdb's own name resolution does.
# Every sort key states its direction and the place of NULLs, because
# `SET default_order` and `SET default_null_order` change the defaults;
# names are compared as bytes (see duckdb_client_fold_case_sql()).
# current_schemas(false) gives that order (current_schemas(true) starts with
# the "main" of the temporary database); schemas that duckdb searches
# in addition, such as "main", come after them.
# The types are duckdb's own type names (e.g. "INTEGER", "INTERVAL"),
# as the database names them, like the Kazam client's.
# A view keeps the columns that duckdb recorded when it was created,
# even if its base table has been dropped since and querying it fails.
duckdb_client_table_columns <- function(con, name) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("A table name must be a single string.", call. = FALSE)
  }
  sql <- paste(
    "SELECT database_name, schema_name, table_name, column_name, data_type,",
    "database_name = 'temp' AS temporary,",
    "list_position(",
    duckdb_client_fold_schemas_sql("current_schemas(false)"),
    ",",
    duckdb_client_fold_case_sql("schema_name"),
    ") AS position",
    "FROM duckdb_columns()",
    "WHERE NOT internal AND",
    duckdb_client_fold_case_sql("table_name"),
    "= encode(?) AND (",
    "(database_name = 'temp' AND schema_name = 'main') OR",
    "(database_name = current_database()",
    "AND list_contains(",
    duckdb_client_fold_schemas_sql("current_schemas(true)"),
    ",",
    duckdb_client_fold_case_sql("schema_name"),
    "))",
    ")",
    "ORDER BY temporary DESC NULLS LAST, position ASC NULLS LAST,",
    "schema_name ASC NULLS LAST, column_index ASC NULLS LAST"
  )
  columns <- duckdb_client_rethrow(
    DBI::dbGetQuery(
      con$connection,
      sql,
      params = list(duckdb_client_fold_case(name))
    )
  )
  if (nrow(columns) == 0L) {
    stop("Table not found: ", name, call. = FALSE)
  }
  # The first row belongs to the table that the name finds.
  table <- columns[c("database_name", "schema_name", "table_name")]
  first <- Reduce(`&`, Map(`==`, table, table[1L, ]))
  list(names = columns$column_name[first], types = columns$data_type[first])
}

# Like kazam_client_drop_table(), removes a table with a DROP statement,
# written in duckdb's SQL.
# duckdb resolves a bare name as duckdb_client_tables() and
# duckdb_client_table_exists() assume: regardless of ASCII case,
# a temporary table first, then the schemas on the search path,
# so the table that is dropped is the one these two see by that name.
# duckdb has no DROP TEMPORARY TABLE: its temporary tables live in
# the schema "main" of the database "temp", so `temporary = TRUE`
# names the table there, which never reaches a table of another schema.
# A view is not a table and is not dropped (duckdb reports an error).
# The name is quoted by duckdb, which knows its own quoting rules.
duckdb_client_drop_table <- function(
  con,
  name,
  temporary = FALSE,
  fail_if_missing = TRUE
) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("A table name must be a single string.", call. = FALSE)
  }
  sql <- paste0(
    "DROP TABLE ",
    if (!fail_if_missing) "IF EXISTS ",
    if (temporary) "temp.main.",
    DBI::dbQuoteIdentifier(con$connection, name)
  )
  duckdb_client_rethrow(DBI::dbExecute(con$connection, sql))
  invisible(con)
}

# Statements -------------------------------------------------------------------

# Like kazam_client_prepare(), prepares a statement and returns a handle,
# an environment of class "duckdb_client_statement" with the same fields
# as the Kazam client's, except that the duckdb result stands in for
# the server's statement id: it is NULL once the statement has been finalized.
# duckdb prepares the SQL when it is sent; a statement without placeholders
# is also run right away and its rows are kept by duckdb until they are fetched,
# so preparing and executing it cost one call to duckdb.
# A statement with placeholders waits for values, as in the Kazam client.
duckdb_client_prepare <- function(con, sql) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (duckdb_client_is_multi_statement(sql)) {
    # duckdb would run all statements but keep only the result of the last.
    stop("Only one SQL statement can be sent at a time.", call. = FALSE)
  }
  stmt <- new.env(parent = emptyenv())
  stmt$connection <- con
  stmt$sql <- sql
  stmt$result <- duckdb_client_rethrow(DBI::dbSendQuery(con$connection, sql))
  # The prepared statement knows the number of its placeholders,
  # as duckdb_nparams() does in duckdb's C API.
  # duckdb's R package offers no function for that: `stmt_lst` is internal
  # to duckdb's result objects, as are `return_type` and `env` below.
  stmt$n_params <- stmt$result@stmt_lst$n_param
  # Whether duckdb has run the statement since it was prepared or executed,
  # see duckdb_client_execute().
  stmt$fresh <- stmt$n_params == 0
  stmt$columns <- NULL
  stmt$completed <- FALSE
  stmt$row_count <- 0L
  stmt$rows_affected <- NA_integer_
  class(stmt) <- "duckdb_client_statement"
  stmt
}

# Like kazam_client_n_params().
duckdb_client_n_params <- function(stmt) {
  stmt$n_params
}

# Like kazam_client_execute(), runs the statement and describes its result.
# For a statement without placeholders duckdb did that when preparing;
# executing it again sends the SQL again, because duckdb runs
# such a statement only once.
# A statement with placeholders runs with the values bound last,
# see duckdb_client_execute_bound().
# As for the Kazam client, a query reports its columns,
# any other statement, such as INSERT, has none and is complete at once.
duckdb_client_execute <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  if (stmt$n_params > 0) {
    return(duckdb_client_execute_bound(stmt))
  }
  if (!stmt$fresh) {
    DBI::dbClearResult(stmt$result)
    stmt$result <- NULL
    stmt$result <- duckdb_client_rethrow(
      DBI::dbSendQuery(stmt$connection$connection, stmt$sql)
    )
  }
  stmt$fresh <- FALSE
  duckdb_client_describe_result(stmt)
}

# Records what executing a statement left behind in duckdb:
# its columns, whether it is complete, and how many rows it affected.
duckdb_client_describe_result <- function(stmt) {
  # Not only SELECT returns rows, also e.g. INSERT ... RETURNING, PRAGMA,
  # and EXPLAIN.
  query <- duckdb_client_is_query(stmt)
  if (query) {
    stmt$columns <- duckdb_client_columns_of(stmt$result)
  } else {
    stmt$columns <- list(names = character(), types = character())
  }
  stmt$completed <- !query
  stmt$rows_affected <- as.integer(DBI::dbGetRowsAffected(stmt$result))
  stmt$row_count <- 0L
  invisible(stmt)
}

# Whether a prepared statement returns rows: duckdb tells that by the kind
# of result it prepared, internal to its result objects like `n_param`.
duckdb_client_is_query <- function(stmt) {
  identical(stmt$result@stmt_lst$return_type, "QUERY_RESULT")
}

# Like kazam_client_bind(), remembers values for the placeholders
# of a prepared statement, to be used by the next execution.
# `params` holds one typed value per placeholder, see glue_param():
# its Kazam type and a vector in the storage of the Kazam server,
# with one element per set of values (a batch).
# duckdb binds R vectors of the classes it returns itself,
# see duckdb_client_param_value(), so the values are converted here.
# Nothing is sent to duckdb yet: duckdb runs a statement when values are bound,
# the Kazam client only when it is executed.
duckdb_client_bind <- function(stmt, params) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$params <- lapply(params, function(param) {
    duckdb_client_param_value(param$type, param$value)
  })
  # The result of an earlier execution is gone:
  # nothing has been fetched from the next one yet.
  stmt$columns <- NULL
  stmt$completed <- FALSE
  stmt$row_count <- 0L
  invisible(stmt)
}

# A bound value as the R vector that duckdb binds as the Kazam type `type`,
# from the storage of the Kazam server, see kazam_server_types:
# days and seconds since 1970-01-01 UTC become dates and timestamps,
# and BIGINT a 64-bit integer if bit64 is installed
# (see duckdb_client_bigint()), else a double;
# an integer64 from the glue stays as it is.
# A time of day, seconds since midnight, has no R class that duckdb binds as TIME:
# duckdb binds a difftime as an INTERVAL, which it cannot cast to TIME or compare
# with a TIME, e.g. in `INSERT INTO t VALUES (?)` or `WHERE a = ?`
# for a TIME column `a`, or in `CAST(? AS TIME)`.
# So a time is bound as text, such as "12:34:56.5", which duckdb casts to TIME
# wherever a TIME is expected.
# Where nothing tells duckdb to expect a TIME, the value stays text:
# `SELECT ?` returns a string, not a time of day, as does the column of
# `SELECT ? UNION ALL SELECT a`, and `? = '12:34:56.5'` compares strings.
# The text is written like the literal that DBI's dbQuoteLiteral() writes
# for a single time, so that such a comparison with a quoted time holds
# when the times are equal.
# Arithmetic on a time fails, because duckdb cannot choose a function
# for text: `a + ?` for a TIME column `a`, `? + INTERVAL 1 HOUR`, `epoch(?)`.
# Casting the placeholder tells duckdb what to expect:
# `CAST(? AS TIME) + INTERVAL 1 HOUR`, `epoch(CAST(? AS TIME))`,
# and `a + CAST(? AS INTERVAL)` to add a duration to a time.
# A difftime, bound as an INTERVAL, would make these work
# but break the comparisons and casts above, which are more common.
# Booleans, integers, doubles, strings, and blobs (lists of raw vectors)
# are bound as they are.
duckdb_client_param_value <- function(type, value) {
  switch(
    type,
    # An integer64 is bound as it is, exactly, see glue_param().
    BIGINT = if (inherits(value, "integer64")) {
      value
    } else if (requireNamespace("bit64", quietly = TRUE)) {
      bit64::as.integer64(value)
    } else {
      value
    },
    DATE = structure(value, class = "Date"),
    TIME = duckdb_client_time_text(value),
    TIMESTAMP = structure(value, class = c("POSIXct", "POSIXt"), tzone = "UTC"),
    value
  )
}

# Seconds since midnight as text that duckdb casts to TIME, such as "12:34:56"
# or "12:34:56.5", written as DBI's dbQuoteLiteral() writes a single time:
# without trailing zeros, the sign in front of the hours ("-00:00:01"),
# and hours beyond 23 as they are ("25:00:00").
# duckdb accepts up to "24:00:00" as a TIME and refuses longer times,
# as it refuses all negative ones.
# An infinite time has no such text and is an error.
# The seconds are rounded to microseconds, the precision of duckdb's TIME,
# so 4e-07 seconds become "00:00:00" (DBI writes "00:00:00.000000"),
# while the Kazam engine keeps such a value as it is.
duckdb_client_time_text <- function(seconds) {
  # Rounded first, so that 59.9999999 seconds become a minute, not "60".
  if (any(is.infinite(seconds))) {
    stop("A time must be finite to be bound.", call. = FALSE)
  }
  seconds <- round(seconds, 6)
  sign <- ifelse(seconds < 0, "-", "")
  seconds <- abs(seconds)
  fraction <- sub("\\.$", "", sub("0+$", "", sprintf("%09.6f", seconds %% 60)))
  text <- sprintf(
    "%s%02.0f:%02d:%s",
    sign,
    # A double: the hours of a long time do not fit into an integer.
    seconds %/% 3600,
    as.integer(seconds %% 3600 %/% 60),
    fraction
  )
  text[is.na(seconds)] <- NA_character_
  text
}

# Executes a statement with placeholders with the values bound last,
# see duckdb_client_bind().
# With a batch of values, duckdb runs the statement once per set of values,
# stacks the rows of a query and adds up the rows a statement affects,
# as the Kazam server does.
# An empty batch runs nothing in duckdb, which then knows no columns.
# The Kazam server runs a query once without values and returns none of its rows,
# so here the query runs with missing values, and duckdb_client_fetch()
# drops its rows; any other statement does nothing.
duckdb_client_execute_bound <- function(stmt) {
  params <- stmt$params
  if (is.null(params)) {
    stop("No values have been bound to the statement.", call. = FALSE)
  }
  stmt$empty <- length(params[[1]]) == 0
  if (stmt$empty) {
    if (!duckdb_client_is_query(stmt)) {
      stmt$columns <- list(names = character(), types = character())
      stmt$completed <- TRUE
      stmt$rows_affected <- 0L
      stmt$row_count <- 0L
      return(invisible(stmt))
    }
    # Indexing with NA keeps the class: one missing value of each type.
    params <- lapply(params, function(x) x[NA_integer_])
  }
  duckdb_client_rethrow(DBI::dbBind(stmt$result, unname(params)))
  duckdb_client_describe_result(stmt)
}

# Whether `sql` holds more than one statement: a semicolon that is followed
# by more than white space and comments.
# The SQL is scanned once from left to right, as duckdb's lexer does,
# so that a semicolon, a quote, or a comment marker inside one construct
# does not count for another: 'strings' and E'strings' (with \ escapes),
# "quoted names" (a doubled quote stands for itself in both),
# -- comments to the end of the line, /* nested /* comments */ */,
# and $$dollar$$ or $tag$dollar$tag$ quotes.
# An unterminated construct counts as a single statement:
# duckdb then reports the syntax error.
duckdb_client_is_multi_statement <- function(sql) {
  chars <- strsplit(sql, "")[[1]]
  n <- length(chars)
  at <- function(i, text) {
    identical(substr(sql, i, i + nchar(text) - 1), text)
  }
  # The position just after the closing `quote` of a construct whose content
  # starts at `i`, or NA if it is unterminated.
  # A doubled quote stands for itself; in E'strings', so does \'.
  skip_quoted <- function(i, quote, backslash = FALSE) {
    while (i <= n) {
      if (backslash && chars[[i]] == "\\") {
        i <- i + 2
      } else if (chars[[i]] == quote) {
        if (i < n && chars[[i + 1]] == quote) {
          i <- i + 2
        } else {
          return(i + 1)
        }
      } else {
        i <- i + 1
      }
    }
    NA
  }

  semicolon <- FALSE
  i <- 1
  while (!is.na(i) && i <= n) {
    char <- chars[[i]]
    if (at(i, "--")) {
      newline <- regexpr("\n", substr(sql, i, n), fixed = TRUE)
      i <- if (newline < 0) n + 1 else i + newline
    } else if (at(i, "/*")) {
      depth <- 1
      i <- i + 2
      while (depth > 0 && i <= n) {
        if (at(i, "/*")) {
          depth <- depth + 1
          i <- i + 2
        } else if (at(i, "*/")) {
          depth <- depth - 1
          i <- i + 2
        } else {
          i <- i + 1
        }
      }
      if (depth > 0) {
        return(FALSE)
      }
    } else if (grepl("\\s", char) || (semicolon && char == ";")) {
      # Empty statements between semicolons do not count.
      i <- i + 1
    } else if (semicolon) {
      return(TRUE)
    } else if (char == ";") {
      semicolon <- TRUE
      i <- i + 1
    } else if (char == "'" || char == '"') {
      i <- skip_quoted(i + 1, char)
    } else if (
      char %in%
        c("E", "e") &&
        i < n &&
        chars[[i + 1]] == "'" &&
        (i == 1 || !grepl("[[:alnum:]_$]", chars[[i - 1]]))
    ) {
      i <- skip_quoted(i + 2, "'", backslash = TRUE)
    } else if (
      char == "$" && (i == 1 || !grepl("[[:alnum:]_]", chars[[i - 1]]))
    ) {
      # A tag does not start with a digit, so $1 is a placeholder.
      tag <- regmatches(
        substr(sql, i, n),
        regexpr("^\\$([A-Za-z_][A-Za-z0-9_]*)?\\$", substr(sql, i, n))
      )
      if (length(tag) == 0) {
        i <- i + 1
      } else {
        rest <- substr(sql, i + nchar(tag), n)
        end <- regexpr(tag, rest, fixed = TRUE)
        if (end < 0) {
          return(FALSE)
        }
        i <- i + nchar(tag) + end + nchar(tag) - 1
      }
    } else {
      i <- i + 1
    }
  }
  FALSE
}

# The names and Kazam types, see kazam_client_types(), of the columns
# of an executed duckdb result, from what duckdb's prepared statement
# reports about them: their names and the R classes duckdb converts them to,
# in `stmt_lst`, which is internal to duckdb's result objects.
# Before values are bound, duckdb may not know a column's type
# ("unknown", e.g. for `SELECT $1`): the rows, which duckdb has converted
# to R by now (in `env`, also internal), tell it then.
duckdb_client_columns_of <- function(result) {
  rows <- result@env$resultset
  names <- result@stmt_lst$names
  rtypes <- result@stmt_lst$rtypes
  if (identical(names, "unknown")) {
    names <- names(rows)
    rtypes <- rep("unknown", length(rows))
  }
  types <- character(length(rows))
  for (i in seq_along(rows)) {
    types[[i]] <- duckdb_client_column_type(rtypes[[i]], rows[[i]])
  }
  list(names = names, types = types)
}

# The Kazam type of a column with R class `rtype`, as duckdb reports it,
# and values `x`.
# duckdb reports all 64-bit integers and doubles as "numeric":
# the rows are integer64 for BIGINT if bit64 is installed,
# see duckdb_client_bigint().
# Other types that duckdb converts to the same classes as Kazam's types
# cannot be told apart: e.g. INTERVAL and TIME WITH TIME ZONE look like TIME,
# UBIGINT like BIGINT. Lists and structs have no counterpart in Kazam.
duckdb_client_column_type <- function(rtype, x) {
  if (identical(rtype, "unknown")) {
    rtype <- class(x)[[1]]
    if (inherits(x, "integer64")) {
      rtype <- "numeric"
    } else if (is.list(x) && !is.data.frame(x)) {
      is_raw <- vapply(x, function(v) is.null(v) || is.raw(v), logical(1))
      rtype <- if (all(is_raw)) "raw" else "list"
    }
  }
  switch(
    rtype,
    integer = "INTEGER",
    numeric = if (inherits(x, "integer64")) "BIGINT" else "DOUBLE",
    character = ,
    factor = "VARCHAR",
    logical = "BOOLEAN",
    Date = "DATE",
    difftime = "TIME",
    POSIXct = "TIMESTAMP",
    raw = "BLOB",
    stop("Unsupported duckdb column type: ", rtype, call. = FALSE)
  )
}

# Like kazam_client_columns(), describes the columns of an executed statement,
# as duckdb_client_execute() stored them.
duckdb_client_columns <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  if (is.null(stmt$columns)) {
    stop("The statement has not been executed.", call. = FALSE)
  }
  list(names = stmt$columns$names, types = stmt$columns$types)
}

# Like kazam_client_fetch(), returns the next `n` rows of an executed query
# (all remaining rows for a negative `n`) as typed columns,
# and remembers whether the last row has been sent and how many rows were.
# duckdb keeps the rows of the result and hands them out in chunks,
# already converted to R vectors, see duckdb_client_column_value().
duckdb_client_fetch <- function(stmt, n) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  rows <- duckdb_client_rethrow(DBI::dbFetch(stmt$result, n = n))
  if (isTRUE(stmt$empty)) {
    # An empty batch, see duckdb_client_execute_bound().
    rows <- rows[0, , drop = FALSE]
  }
  # duckdb knows that a result without rows is complete before any fetch,
  # the Kazam client only learns it from a fetch: asking after the fetch
  # gives the same answer for both.
  stmt$completed <- DBI::dbHasCompleted(stmt$result)
  stmt$row_count <- stmt$row_count + nrow(rows)
  list(
    names = stmt$columns$names,
    types = stmt$columns$types,
    columns = unname(Map(duckdb_client_column_value, stmt$columns$types, rows)),
    nrow = nrow(rows)
  )
}

# Like kazam_client_sql(), returns the SQL text the statement was prepared from.
# The handle remembers it from duckdb_client_prepare(), so duckdb is not asked;
# a finalized handle refuses, as for every other verb.
duckdb_client_sql <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$sql
}

# Like kazam_client_has_completed(), reports whether the last row has been sent,
# from what the last fetch stored (see duckdb_client_fetch()),
# so the answer is FALSE until a fetch reaches the end, as for the Kazam client.
duckdb_client_has_completed <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$completed
}

# Like kazam_client_row_count(), reports how many rows have been fetched so far:
# duckdb_client_fetch() adds each fetch's rows to the count,
# which starts at zero, also for statements that return no rows.
duckdb_client_row_count <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$row_count
}

# Like kazam_client_rows_affected(), reports how many rows executing the statement changed:
# duckdb_client_execute() stores what duckdb reported then,
# zero for a query, NA before the statement has been executed.
duckdb_client_rows_affected <- function(stmt) {
  if (is.null(stmt$result)) {
    stop("The statement has been finalized.", call. = FALSE)
  }
  stmt$rows_affected
}

# Like kazam_client_statement_is_open(), tells whether a statement handle
# can still be used: it has not been finalized, and its connection is open.
# duckdb invalidates its results when the connection closes, so checking the
# connection covers that too. Like dbIsValid(), this never fails.
duckdb_client_statement_is_open <- function(stmt) {
  !is.null(stmt$result) && duckdb_client_is_open(stmt$connection)
}

# A column as duckdb converted it, in the storage that the Kazam client uses
# for its type, see kazam_server_types, with one exception:
# BIGINT stays a 64-bit integer (integer64 from the bit64 package)
# if bit64 is installed, see duckdb_client_bigint(),
# because a double is exact only up to 2^53;
# the glue converts either as the `bigint` argument of dbConnect() asks.
# As integer64, the smallest BIGINT, -2^63, is NA: bit64 uses its bit pattern
# for missing values.
# duckdb returns an ENUM as a factor, which becomes VARCHAR.
duckdb_client_column_value <- function(type, x) {
  switch(
    type,
    VARCHAR = as.character(x),
    x
  )
}

# Like kazam_client_finalize(), frees the result, which duckdb holds until then.
# Finalizing again, or after the connection has been closed, does nothing.
duckdb_client_finalize <- function(stmt) {
  if (!is.null(stmt$result) && duckdb_client_is_open(stmt$connection)) {
    DBI::dbClearResult(stmt$result)
  }
  stmt$result <- NULL
  invisible(stmt)
}

# Transactions -----------------------------------------------------------------

# Like kazam_client_begin(), starts a transaction with the SQL statement BEGIN,
# and duckdb, the "server", keeps track of it, so the client remembers nothing.
# A second BEGIN is an error in duckdb as in the Kazam server,
# but duckdb also aborts the transaction that is already active:
# its changes are lost, even at COMMIT.
# The Kazam server refuses the second BEGIN and leaves the first one alone,
# so the client asks duckdb first and refuses a nested BEGIN itself,
# with the Kazam server's message.
# A BEGIN sent as plain SQL, for example through dbExecute(), reaches duckdb
# unchecked and behaves as duckdb does.
duckdb_client_begin <- function(con) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (duckdb_client_in_transaction(con)) {
    stop("A transaction is already active.", call. = FALSE)
  }
  duckdb_client_rethrow(DBI::dbExecute(con$connection, "BEGIN TRANSACTION"))
  invisible(con)
}

# Like kazam_client_commit(), ends the transaction with the SQL statement COMMIT.
# duckdb also errors when no transaction is active, but with its own message,
# so the client asks duckdb first and uses the Kazam server's message.
# A transaction that an error has aborted can't be committed in duckdb:
# a COMMIT would silently roll it back instead.
# Asking duckdb_client_in_transaction() fails with duckdb's
# "transaction is aborted" error first, which reaches dbCommit(),
# and the transaction stays active until it is rolled back.
duckdb_client_commit <- function(con) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  if (!duckdb_client_in_transaction(con)) {
    stop("No transaction is active.", call. = FALSE)
  }
  duckdb_client_rethrow(DBI::dbExecute(con$connection, "COMMIT"))
  invisible(con)
}

# Like kazam_client_rollback(), discards the transaction with the SQL statement
# ROLLBACK, and without one uses the Kazam server's message, as for COMMIT.
# Unlike BEGIN and COMMIT, ROLLBACK must also end a transaction that an error
# has aborted: that is the only way out of the aborted state.
# Asking duckdb_client_in_transaction() then fails with duckdb's
# "transaction is aborted" error, so that error, and only that one,
# counts as an active transaction; any other error reaches the caller.
duckdb_client_rollback <- function(con) {
  if (!duckdb_client_is_open(con)) {
    stop("The connection is closed.", call. = FALSE)
  }
  active <- tryCatch(
    duckdb_client_in_transaction(con),
    error = function(e) {
      if (!grepl("aborted", conditionMessage(e))) {
        stop(e)
      }
      TRUE
    }
  )
  if (!active) {
    stop("No transaction is active.", call. = FALSE)
  }
  duckdb_client_rethrow(DBI::dbExecute(con$connection, "ROLLBACK"))
  invisible(con)
}

# Whether a transaction started with BEGIN is active on the connection.
# duckdb has no exported function that tells (calling an internal one
# through ::: would trip R CMD check), but it reports the id of the current
# transaction: outside BEGIN, each statement runs in a transaction of its own,
# so two statements in a row see different ids, inside BEGIN the same one.
# A transaction that an error has aborted refuses both statements;
# that error reaches the caller, which is right for BEGIN and COMMIT:
# the transaction is still active until it is rolled back.
# duckdb_client_rollback() catches it instead.
duckdb_client_in_transaction <- function(con) {
  sql <- "SELECT txid_current() AS id"
  first <- duckdb_client_rethrow(DBI::dbGetQuery(con$connection, sql))
  second <- duckdb_client_rethrow(DBI::dbGetQuery(con$connection, sql))
  identical(first$id, second$id)
}
