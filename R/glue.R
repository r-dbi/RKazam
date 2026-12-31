#' @include RKazam-package.R
NULL

# Glue between the DBI methods and the database client.
#
# The DBI methods in R/db*_*.R validate their arguments and call the
# glue_*() functions defined here.
# The glue owns the state of DBI objects and converts between the conventions
# of R and DBI and those of the client in R/kazam-client.R.
# The DBI methods never call the client or the server directly.

# Driver ----------------------------------------------------------------------

# A driver object holds no resources: there is nothing to open or to close
# before connecting, so a driver is always valid.
# A back end that loads a shared library or starts a service would check here
# that it is still available.
glue_driver_is_valid <- function(drv) {
  TRUE
}

# DBI asks for the version of the back-end package and of the client library.
# The package version comes from R, the client reports its own version,
# and both are returned as package_version objects so that they can be compared.
glue_driver_info <- function(drv) {
  list(
    driver.version = utils::packageVersion(utils::packageName()),
    client.version = package_version(kazam_client_version())
  )
}

# State -----------------------------------------------------------------------

# A DBI object keeps everything that changes over its lifetime,
# such as the client handle, in an environment in its `state` slot.
# Environments are not copied when an S4 object is modified,
# so every copy of a connection sees the same state.
glue_new_state <- function() {
  new.env(parent = emptyenv())
}

# Called from the initialize() methods of the classes with a `state` slot.
# Without it, all objects created with a bare `new()` would share one environment,
# the default value of the slot in the class prototype.
# Only that environment is replaced:
# an object that is initialized again, or copied with `new(class, object)`,
# keeps its state, and so stays linked to the original.
glue_fresh_state <- function(object) {
  prototype <- methods::getClass(class(object))@prototype
  if (identical(object@state, attr(prototype, "state"))) {
    object@state <- glue_new_state()
  }
  object
}

# Whether bit64 is installed: it holds 64-bit integers exactly, but is only suggested.
# A function of its own, so that tests can pretend that it is missing.
glue_has_bit64 <- function() {
  requireNamespace("bit64", quietly = TRUE)
}

# Connection ------------------------------------------------------------------

# Opens a client connection to the database and keeps its handle
# in a new state environment for the KazamConnection object.
glue_connect <- function(dbname, bigint = "numeric") {
  state <- glue_new_state()
  state$client <- kazam_client_connect(dbname)
  # How to return 64-bit integers, see glue_column().
  state$bigint <- bigint
  state
}

# A connection is valid while its client handle is open.
# A connection object created with a bare `new()` has no client handle at all.
glue_connection_is_valid <- function(conn) {
  client <- conn@state$client
  !is.null(client) && kazam_client_is_open(client)
}

# Closes the client connection and forgets the handle,
# so that the connection object is no longer valid
# and holds no reference to resources that are gone.
glue_disconnect <- function(conn) {
  client <- conn@state$client
  if (!is.null(client)) {
    had_open_result <- glue_close_result_of(conn)
    kazam_client_disconnect(client)
    conn@state$client <- NULL
    # DBI asks for a warning if a result is still open, as a hint to clear it.
    # It comes last, because `options(warn = 2)` turns it into an error,
    # which must not keep the connection open.
    if (had_open_result) {
      warning(
        "There is an open result set, which is now closed.",
        call. = FALSE
      )
    }
  }
  invisible(conn)
}

# DBI asks for the version of the server and for the coordinates of the connection.
# The client asks the server for its version and knows what it connected to.
# Kazam runs inside the R process, without users or a network,
# so the components that do not apply are NA, as the DBI specification asks.
# A password is never part of the result.
glue_connection_info <- function(conn) {
  client <- glue_client(conn)
  list(
    db.version = kazam_client_server_version(client),
    dbname = kazam_client_dbname(client),
    username = NA_character_,
    host = NA_character_,
    port = NA_character_
  )
}

# The names of the tables that the connection sees, temporary ones included,
# as a character vector (empty if there are none).
glue_list_tables <- function(conn) {
  kazam_client_tables(glue_client(conn))
}

# The objects that the connection sees, as dbListObjects() describes them:
# a data frame with a list column `table` of Id objects
# and a logical column `is_prefix`.
# Kazam has no schemas, so every object is a table (temporary ones included),
# named by an Id with only a table component, and none is a prefix.
# For the same reason, nothing lies below a prefix:
# any prefix gives an empty result, once the connection is known to be open.
glue_list_objects <- function(conn, prefix = NULL) {
  client <- glue_client(conn)
  if (is.null(prefix)) {
    tables <- kazam_client_tables(client)
  } else {
    # DBI asks for prefixes to be processed with dbUnquoteIdentifier(),
    # which rejects anything that is not a valid identifier.
    dbUnquoteIdentifier(conn, prefix)
    tables <- character()
  }
  objects <- data.frame(
    table = I(lapply(unname(tables), function(x) Id(table = x))),
    stringsAsFactors = FALSE
  )
  objects$is_prefix <- rep_len(FALSE, nrow(objects))
  objects
}

# Whether the connection sees a table of that name, temporary ones included.
# DBI allows the name as a plain string, as SQL quoted by dbQuoteIdentifier(),
# or as an Id; the server wants the plain name, so quoted names are unquoted.
glue_exists_table <- function(conn, name) {
  kazam_client_table_exists(glue_client(conn), glue_table_name(conn, name))
}

# The names of the columns of a table, in order, as the table stores them.
# The table name takes the same forms as in glue_exists_table();
# a table that the connection does not see is an error from the server.
glue_list_fields <- function(conn, name) {
  client <- glue_client(conn)
  kazam_client_table_columns(client, glue_table_name(conn, name))$names
}

# The plain name of a table, from a string, quoted SQL, or an Id.
# Quoting first validates the name (no NA, a single name)
# and gives all three forms the same shape, which unquoting then undoes.
# Kazam has no schemas, so an Id may only have a table component,
# and that component must not be empty.
glue_table_name <- function(conn, name) {
  quoted <- dbQuoteIdentifier(conn, name)
  if (length(quoted) != 1L) {
    stop("The table name must be a single string.", call. = FALSE)
  }
  id <- dbUnquoteIdentifier(conn, quoted)[[1]]
  components <- id@name
  # Unquoting "" yields no components at all, not an empty table name.
  if (length(components) == 0L || !all(nzchar(components))) {
    stop("A table name must not be empty.", call. = FALSE)
  }
  if (length(components) != 1L) {
    stop("Kazam does not support schemas in table names.", call. = FALSE)
  }
  unname(components)
}

# The client handle of an open connection, or an error.
glue_client <- function(conn) {
  client <- conn@state$client
  if (is.null(client)) {
    stop("The connection is closed.", call. = FALSE)
  }
  client
}

# Transactions ----------------------------------------------------------------

# The server keeps track of the transaction, so glue keeps no state of its own:
# whether one is active, and nesting errors, come from the server.
glue_begin <- function(conn) {
  kazam_client_begin(glue_client(conn))
  invisible(TRUE)
}

# Commits the transaction; without one, the server's error reaches the caller.
glue_commit <- function(conn) {
  kazam_client_commit(glue_client(conn))
  invisible(TRUE)
}

# Rolls the transaction back; without one, the server's error reaches the caller.
glue_rollback <- function(conn) {
  kazam_client_rollback(glue_client(conn))
  invisible(TRUE)
}

# Runs `code` in a transaction of its own, so that it takes effect as a whole or not at all.
# If the caller has already started a transaction, `code` runs as a part of it:
# transactions do not nest, and after a failure the caller has to roll back.
# A back end whose database has savepoints can undo `code` alone in this case.
# on.exit() rolls back whatever ends `code` early:
# DBI's dbWithTransaction() would miss a warning that the caller catches.
glue_with_transaction <- function(conn, code) {
  client <- glue_client(conn)
  if (kazam_client_in_transaction(client)) {
    return(code)
  }

  kazam_client_begin(client)
  success <- FALSE
  on.exit(if (!success) kazam_client_rollback(client))
  code
  kazam_client_commit(client)
  success <- TRUE
}

# Results ---------------------------------------------------------------------

# Sends a query or a statement and returns the state environment
# for the KazamResult object, which holds the client's statement handle.
# The client handles both alike: a statement, such as INSERT,
# is a query whose result has no columns and is complete once executed.
# The statement is prepared, then executed right away,
# with the values in `params` if given, see glue_bind_statement().
# Without `params`, a statement with placeholders waits for values from dbBind().
# A statement that does not get to execute is finalized, so that the server forgets it:
# on.exit() also covers a warning or an interrupt that ends the call.
glue_send_query <- function(conn, statement, params = NULL) {
  client <- glue_client(conn)

  # DBI allows only one open result per connection:
  # the previous one is closed, with a warning.
  # This comes before anything else, because `options(warn = 2)` turns the warning
  # into an error, and the caller then expects that the new statement has not run.
  if (glue_close_result_of(conn)) {
    warning(
      "Closing the previous result set, only one can be open at a time.",
      call. = FALSE
    )
  }

  stmt <- kazam_client_prepare(client, statement)
  success <- FALSE
  on.exit(if (!success) kazam_client_finalize(stmt))
  if (!is.null(params)) {
    glue_bind_statement(stmt, params)
  } else if (kazam_client_n_params(stmt) == 0) {
    kazam_client_execute(stmt)
  }
  success <- TRUE

  state <- glue_new_state()
  state$statement <- stmt
  conn@state$result <- state
  state
}

# Binds values to the placeholders of a result's statement and executes it,
# so that dbFetch() returns the rows for these values.
# Binding again starts over, also if not all rows have been fetched.
glue_bind <- function(res, params) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  glue_bind_statement(stmt, params)
  invisible(res)
}

# Binds values given as an Arrow array stream (nanoarrow), for dbBindArrow():
# one column per placeholder, one row per set of values.
# The stream is converted to a data frame of R vectors,
# which are then bound like the `params` of dbBind(), see glue_bind().
# Every column of an Arrow stream has a name: for positional placeholders
# DBI asks for empty names, other names are an error, as in dbBind().
glue_bind_arrow <- function(res, params) {
  values <- as.list(glue_arrow_data(params))
  if (all(names(values) == "")) {
    names(values) <- NULL
  }
  glue_bind(res, values)
}

# Reads all rows of an Arrow array stream (nanoarrow) into a data frame,
# also if they are spread over several arrays (batches).
# nanoarrow converts 64-bit integers to doubles by default,
# which glue_param() would bind as DOUBLE: with bit64, they stay
# integer64 and are bound as BIGINT, like integer64 parameters of dbBind(),
# with a warning if the server cannot store them exactly.
# Without bit64, the values are already doubles, and the warning comes from here.
glue_arrow_data <- function(value) {
  glue_require_nanoarrow()
  stream <- nanoarrow::as_nanoarrow_array_stream(value)
  schema <- stream$get_schema()
  is_int64 <- glue_arrow_is_int64(schema)
  ptype <- nanoarrow::infer_nanoarrow_ptype(schema)
  if (any(is_int64) && glue_has_bit64()) {
    ptype[is_int64] <- list(bit64::integer64())
  }
  data <- nanoarrow::convert_array_stream(stream, to = ptype)
  if (!glue_has_bit64()) {
    glue_warn_inexact(data[is_int64])
  }
  data
}

# The columns of a table for Arrow data, as SQL types with their names.
# `value` is a schema or anything that nanoarrow knows the schema of;
# a stream is not read, so its rows can still be inserted.
glue_arrow_fields <- function(value) {
  glue_require_nanoarrow()
  if (!inherits(value, "nanoarrow_schema")) {
    value <- nanoarrow::infer_nanoarrow_schema(value)
  }
  fields <- glue_data_type(nanoarrow::infer_nanoarrow_ptype(value))
  # In R, these are doubles, see glue_arrow_data().
  fields[glue_arrow_is_int64(value)] <- "BIGINT"
  fields
}

# Which columns of an Arrow schema are 64-bit integers.
glue_arrow_is_int64 <- function(schema) {
  vapply(schema$children, function(x) x$format == "l", logical(1))
}

# Checks `params` as the DBI specification asks, converts each element
# to a typed value for the client, see glue_param(), then binds and executes.
# `params` is a list with one element per placeholder,
# each a vector with one element per set of values: the client sends them
# as a batch, and the server executes the statement once per set.
# The results of a query are stacked, and the rows affected by a statement add up,
# as if binding and executing each set of values separately.
# This is slow for many rows, also in dbAppendTable() and dbWriteTable():
# a back end whose database can load data in bulk has a method for them that does.
# Kazam's placeholders, `?` and `$1`, are positional: values are matched
# by their position, and names are an error, as they would match nothing.
glue_bind_statement <- function(stmt, params) {
  n_params <- kazam_client_n_params(stmt)
  if (n_params == 0) {
    stop("The statement has no placeholders to bind values to.", call. = FALSE)
  }
  # An atomic vector, such as c(1, "a"), holds one value per placeholder,
  # as if it were a list of vectors of length one.
  if (is.atomic(params) && !is.null(params)) {
    params <- as.list(params)
  }
  if (!is.list(params)) {
    stop("`params` must be a list.", call. = FALSE)
  }
  if (length(params) != n_params) {
    stop(
      "The statement has ",
      n_params,
      if (n_params == 1) " placeholder" else " placeholders",
      ", but `params` has ",
      length(params),
      if (length(params) == 1) " value." else " values.",
      call. = FALSE
    )
  }
  if (!is.null(names(params))) {
    stop(
      "`params` must not be named: Kazam supports only positional placeholders.",
      call. = FALSE
    )
  }
  lengths <- vapply(params, length, integer(1))
  if (length(unique(lengths)) != 1) {
    stop("All elements of `params` must have the same length.", call. = FALSE)
  }

  # Kazam has no type for factors: like dbAppendTable(), DBI asks
  # to bind them as text, with a warning.
  is_factor <- vapply(params, is.factor, logical(1))
  if (any(is_factor)) {
    warning("Factors converted to character.", call. = FALSE)
  }

  values <- unname(lapply(params, glue_param))
  is_bigint <- vapply(values, function(v) v$type == "BIGINT", logical(1))
  glue_warn_inexact(lapply(values[is_bigint], function(v) v$value))

  kazam_client_bind(stmt, values)
  kazam_client_execute(stmt)
}

# Converts an R vector to a typed value for the client:
# its Kazam type, as dbDataType() maps it (see glue_data_type()),
# and its values in the storage the server uses for that type
# (see kazam_server_types), without any R classes.
# Dates are days and timestamps seconds since 1970-01-01 UTC,
# whatever the time zone they are displayed in;
# times of day are seconds since midnight, whatever their units.
# An unsupported type is an error.
glue_param <- function(x) {
  type <- glue_data_type(x)
  if (inherits(x, "AsIs")) {
    class(x) <- setdiff(class(x), "AsIs")
  }
  value <- switch(
    type,
    BOOLEAN = as.logical(unclass(x)),
    INTEGER = as.integer(unclass(x)),
    # An integer64 stores its bits in a double. as.double() returns them as they are
    # unless bit64 is loaded, and reading a vector from a file does not load it.
    # bit64 warns for each vector that loses precision, glue_bind_statement() warns once.
    BIGINT = {
      loadNamespace("bit64")
      suppressWarnings(as.double(x))
    },
    DOUBLE = as.double(unclass(x)),
    VARCHAR = enc2utf8(as.character(x)),
    BLOB = lapply(unclass(x), function(b) if (is.null(b)) NULL else as.raw(b)),
    DATE = as.double(unclass(x)),
    TIME = as.double(x, units = "secs"),
    TIMESTAMP = as.double(as.POSIXct(x))
  )
  list(type = type, value = unname(value))
}

# Fetches the next `n` rows of a result as a data frame;
# `n = -1` or `n = Inf` fetches all remaining rows.
# The client sends the columns in the storage of the server,
# the glue turns each one into the R type that DBI asks for,
# see glue_column() below.
glue_fetch <- function(res, n, bigint = res@connection@state$bigint) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  # The client knows nothing about Inf: a negative number means "all rows".
  if (is.infinite(n)) {
    n <- -1
  }
  # A statement such as INSERT returns no rows: DBI asks for an empty data frame,
  # with a warning, because fetching from it is most likely a mistake.
  if (length(kazam_client_columns(stmt)$names) == 0) {
    warning(
      "Fetching from a statement, which returns no rows. ",
      "Use dbSendQuery() for queries.",
      call. = FALSE
    )
    return(data.frame())
  }
  chunk <- kazam_client_fetch(stmt, n)

  # Converting may warn, see glue_bigint(), and `options(warn = 2)` turns
  # the warning into an error: the caller then has not seen the rows,
  # so they go back for the next fetch instead of being lost.
  # A client that cannot go back would keep them in the state of the result.
  converted <- FALSE
  on.exit(if (!converted) kazam_client_unfetch(stmt, chunk$nrow))
  columns <- Map(glue_column, chunk$types, chunk$columns, list(bigint))
  converted <- TRUE

  # A data frame built by hand, because data.frame() would split
  # a list column of blobs into many columns.
  structure(
    unname(columns),
    names = chunk$names,
    row.names = .set_row_names(chunk$nrow),
    class = "data.frame"
  )
}

# Fetches all remaining rows of a result as an Arrow array stream
# (nanoarrow), for dbFetchArrow(): a stream of one array,
# see glue_arrow_array().
glue_fetch_arrow <- function(res) {
  array <- glue_arrow_array(res, -1)
  nanoarrow::basic_array_stream(list(array), validate = FALSE)
}

# Fetches the next chunk of rows of a result as one Arrow array (nanoarrow),
# for dbFetchArrowChunk().
# DBI leaves the size of a chunk to the implementation:
# Kazam asks the client for up to `n` rows, as a client library
# fetches a batch of rows per round trip.
# Once all rows have been fetched, the chunk has zero rows,
# but still the columns and types of the result.
glue_fetch_arrow_chunk <- function(res, n = glue_arrow_chunk_size) {
  glue_arrow_array(res, n)
}

# The number of rows in a chunk of dbFetchArrowChunk().
glue_arrow_chunk_size <- 1000L

# Fetches the next `n` rows of a result (all with `n = -1`)
# as an Arrow struct array with one child per column.
# The client has only one way to fetch rows, so the glue fetches a data frame
# and lets nanoarrow convert it, as DBI's default methods for Arrow do.
# The Arrow type of each column comes from its Kazam type, not from the data:
# a BLOB column without any non-NULL value would otherwise look like
# a list of logicals.
# So every chunk of a result has the same schema, even an empty chunk.
glue_arrow_array <- function(res, n) {
  glue_require_nanoarrow()
  data <- glue_fetch(res, n, bigint = "numeric")
  types <- kazam_client_columns(res@state$statement)$types
  # The server stores these types as doubles, which may be infinite
  # or lie outside the range of the integers that Arrow uses for them:
  # nanoarrow would return some other value, NA is honest.
  limits <- c(BIGINT = 2^63, DATE = 2^31, TIME = 2^63 / 1e6, TIMESTAMP = 2^63 / 1e6)
  for (i in which(types %in% names(limits))) {
    x <- as.double(data[[i]])
    limit <- limits[[types[[i]]]]
    data[[i]][!is.na(x) & (x >= limit | x < -limit)] <- NA
  }
  fields <- lapply(types, glue_arrow_type)
  names(fields) <- names(data)
  nanoarrow::as_nanoarrow_array(
    data,
    schema = nanoarrow::na_struct(fields)
  )
}

# Maps a Kazam type to an Arrow type.
# BIGINT becomes a 64-bit integer, which DBI asks for in Arrow results
# whatever the `bigint` argument of dbConnect() says;
# the doubles of the server are converted to it directly,
# so this does not need the bit64 package.
# TIME and TIMESTAMP keep microseconds, as DBI does for timestamps.
glue_arrow_type <- function(type) {
  switch(
    type,
    BOOLEAN = nanoarrow::na_bool(),
    INTEGER = nanoarrow::na_int32(),
    BIGINT = nanoarrow::na_int64(),
    DOUBLE = nanoarrow::na_double(),
    VARCHAR = nanoarrow::na_string(),
    BLOB = nanoarrow::na_binary(),
    DATE = nanoarrow::na_date32(),
    TIME = nanoarrow::na_time64("us"),
    TIMESTAMP = nanoarrow::na_timestamp("us", timezone = "UTC")
  )
}

# nanoarrow is only suggested: only users of the Arrow methods need it.
glue_require_nanoarrow <- function() {
  if (!requireNamespace("nanoarrow", quietly = TRUE)) {
    stop(
      "The nanoarrow package is required for Arrow results.",
      call. = FALSE
    )
  }
}

# Converts a column of a Kazam type to the R type that DBI asks for.
# Most types are stored by the server just as DBI wants them.
# A time of day becomes an hms object, which is a difftime in seconds
# that prints as a time.
# BIGINT is stored as a double; the `bigint` argument of dbConnect()
# decides what the user sees:
#
# | `bigint`    | R type                                        |
# |-------------|-----------------------------------------------|
# | "numeric"   | numeric (the default), warns if not exact     |
# | "integer"   | integer, NA for values out of range           |
# | "integer64" | integer64 from the bit64 package              |
# | "character" | character, the decimal representation         |
glue_column <- function(type, x, bigint = "numeric") {
  switch(
    type,
    TIME = structure(
      as.numeric(x),
      units = "secs",
      class = c("hms", "difftime")
    ),
    BIGINT = glue_bigint(x, bigint),
    x
  )
}

glue_bigint <- function(x, bigint) {
  switch(
    bigint,
    numeric = {
      glue_warn_inexact(list(x))
      x
    },
    # The DBI specification asks to "always return as integer, silently overflow":
    # values out of the range of R's 32-bit integers become NA without a warning.
    integer = suppressWarnings(as.integer(x)),
    integer64 = bit64::as.integer64(x),
    character = ifelse(
      is.na(x),
      NA_character_,
      formatC(x, format = "f", digits = 0)
    )
  )
}

# Kazam stores 64-bit integers as doubles, which are exact only up to 2^53:
# beyond that, the value that the server stores may differ from the one sent.
# Takes a list of vectors, to warn only once for all of them.
glue_warn_inexact <- function(values) {
  is_inexact <- vapply(
    values,
    function(x) any(abs(x) >= 2^53, na.rm = TRUE),
    logical(1)
  )
  if (any(is_inexact)) {
    warning(
      "Values of 64-bit integers beyond 2^53 may be inexact.",
      call. = FALSE
    )
  }
}

# Whether all rows of a result have been fetched.
# Like dbFetch(), this needs a result that has not been cleared.
glue_has_completed <- function(res) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  kazam_client_has_completed(stmt)
}

# The row count of a result is the number of rows fetched from it so far,
# which the client handle keeps track of.
# A cleared result has no handle any more, so this fails, as the DBI spec asks.
glue_row_count <- function(res) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  kazam_client_row_count(stmt)
}

# The number of rows that executing the result's statement changed,
# as the client handle reports it: zero for a query.
# A cleared result has no handle any more, so this fails, as the DBI spec asks.
glue_rows_affected <- function(res) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  kazam_client_rows_affected(stmt)
}

# The statement of a result is the SQL text its client statement handle was prepared from.
# A cleared result has no handle any more, so this fails, as the DBI spec asks.
glue_get_statement <- function(res) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  kazam_client_sql(stmt)
}

# The information dbGetInfo() returns for a result, Arrow or not:
# the same four fields as DBI's default method for DBIResult,
# built from the glue functions behind the individual DBI methods.
# Like those, this fails for a cleared result.
glue_result_info <- function(res) {
  list(
    statement = glue_get_statement(res),
    row.count = glue_row_count(res),
    rows.affected = glue_rows_affected(res),
    has.completed = glue_has_completed(res)
  )
}

# Describes the columns of a result as a data frame with the columns
# `name` and `type`, as DBI asks.
# The names are the ones dbFetch() uses, taken unchanged from the client.
# The type is the R class of the column that dbFetch() returns,
# which depends on the `bigint` argument of dbConnect() for BIGINT columns;
# see glue_column() and the table below.
# Like dbFetch(), this needs a result that has not been cleared.
glue_column_info <- function(res) {
  stmt <- res@state$statement
  if (is.null(stmt)) {
    stop("The result has been cleared.", call. = FALSE)
  }
  columns <- kazam_client_columns(stmt)
  bigint <- res@connection@state$bigint
  types <- vapply(
    columns$types,
    glue_column_class,
    character(1),
    bigint = bigint
  )
  data.frame(
    name = as.character(columns$names),
    type = unname(types),
    stringsAsFactors = FALSE
  )
}

# The R class of a column of a Kazam type, as glue_column() creates it:
#
# | Kazam type | R class                                            |
# |------------|----------------------------------------------------|
# | BOOLEAN    | logical                                            |
# | INTEGER    | integer                                            |
# | BIGINT     | numeric, integer, integer64, or character          |
# | DOUBLE     | numeric                                            |
# | VARCHAR    | character                                          |
# | BLOB       | list (of raw vectors)                              |
# | DATE       | Date                                               |
# | TIME       | hms                                                |
# | TIMESTAMP  | POSIXct                                            |
glue_column_class <- function(type, bigint = "numeric") {
  switch(
    type,
    BOOLEAN = "logical",
    INTEGER = "integer",
    BIGINT = bigint,
    DOUBLE = "numeric",
    VARCHAR = "character",
    BLOB = "list",
    DATE = "Date",
    TIME = "hms",
    TIMESTAMP = "POSIXct",
    stop("Unknown column type: ", type, call. = FALSE)
  )
}

# A result is valid as long as its statement is open:
# it has not been cleared, and its connection has not been closed.
# Like dbIsValid() for connections, this never fails.
glue_result_is_valid <- function(res) {
  stmt <- res@state$statement
  !is.null(stmt) && kazam_client_statement_is_open(stmt)
}

# Closes the open result of a connection, if any.
# Returns whether there was one, so that the caller can warn.
glue_close_result_of <- function(conn) {
  result <- conn@state$result
  conn@state$result <- NULL
  glue_finalize_result(result)
}

# Clears a result: the client finalizes the statement,
# which lets the server free the rows that were not fetched.
# The connection forgets the result if it is still its open one,
# so that the next query does not warn about it.
# Clearing twice is harmless but suspicious, so DBI asks for a warning.
glue_clear_result <- function(res) {
  conn_state <- res@connection@state
  if (identical(conn_state$result, res@state)) {
    conn_state$result <- NULL
  }
  if (!glue_finalize_result(res@state)) {
    warning("The result has already been cleared.", call. = FALSE)
  }
  invisible(TRUE)
}

# Finalizes the statement of a result state, if it is still open.
# The state forgets the statement: dbFetch() and friends then know
# that the result has been cleared.
# Returns whether the statement was open.
glue_finalize_result <- function(state) {
  if (is.null(state) || is.null(state$statement)) {
    return(FALSE)
  }
  kazam_client_finalize(state$statement)
  state$statement <- NULL
  TRUE
}

# Data types ------------------------------------------------------------------

# Maps an R object to the name of a Kazam SQL type.
# The server defines the vocabulary of type names (see kazam_server_types),
# the glue decides which R classes map onto which of these names.
# This is the whole mapping:
#
# | R class                              | Kazam SQL type |
# |--------------------------------------|----------------|
# | logical                              | BOOLEAN        |
# | integer                              | INTEGER        |
# | integer64 (bit64)                    | BIGINT         |
# | numeric                              | DOUBLE         |
# | character, factor, ordered           | VARCHAR        |
# | blob, list of raw vectors            | BLOB           |
# | Date                                 | DATE           |
# | difftime, hms                        | TIME           |
# | POSIXct, POSIXlt                     | TIMESTAMP      |
#
# Classes are checked before the base types they are built on:
# a Date is a double, and a factor is an integer.
# For a data frame, the result has one type per column.
glue_data_type <- function(obj) {
  if (is.data.frame(obj)) {
    return(vapply(obj, glue_data_type, character(1)))
  }

  # I() only marks an object to be used as is, it does not change its type.
  if (inherits(obj, "AsIs")) {
    class(obj) <- setdiff(class(obj), "AsIs")
  }

  type <- if (is.factor(obj)) {
    "VARCHAR"
  } else if (inherits(obj, "blob")) {
    "BLOB"
  } else if (inherits(obj, "integer64")) {
    "BIGINT"
  } else if (inherits(obj, "Date")) {
    "DATE"
  } else if (inherits(obj, "difftime")) {
    "TIME"
  } else if (inherits(obj, c("POSIXct", "POSIXlt"))) {
    "TIMESTAMP"
  } else if (
    is.list(obj) &&
      all(vapply(obj, function(x) is.null(x) || is.raw(x), logical(1)))
  ) {
    "BLOB"
  } else if (is.logical(obj)) {
    "BOOLEAN"
  } else if (is.integer(obj)) {
    "INTEGER"
  } else if (is.numeric(obj)) {
    "DOUBLE"
  } else if (is.character(obj)) {
    "VARCHAR"
  } else {
    stop(
      "Can't map an object of class ",
      paste(class(obj), collapse = "/"),
      " to a Kazam SQL type.",
      call. = FALSE
    )
  }

  # Guard against the mapping drifting away from the server's vocabulary.
  stopifnot(type %in% kazam_client_types())
  type
}
