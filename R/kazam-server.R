# The Kazam server.
#
# This file plays the part of the database server.
# The client in R/kazam-client.R talks to it only through
# kazam_server_request(), which takes a request and returns a reply,
# both plain lists, just like a network protocol.
# The server knows nothing about DBI or about the client's internals.
# All functions are prefixed with kazam_server_.

# Version ----------------------------------------------------------------------

# The version of the server, reported to clients on request.
# It is versioned independently of the client and of the R package.
kazam_server_version <- "0.0.1"

# Types ------------------------------------------------------------------------

# The data types of the Kazam SQL dialect, the one place that defines them.
# The parser will accept exactly these names in CREATE TABLE and CAST,
# and tables will store each column as the R vector given here.
# The names are also understood by duckdb, so that the same SQL works there.
kazam_server_types <- list(
  BOOLEAN = logical(),
  INTEGER = integer(),
  # 64-bit integers are stored as doubles, exact up to 2^53,
  # because base R has no 64-bit integer type.
  BIGINT = double(),
  DOUBLE = double(),
  VARCHAR = character(),
  # Each value is a raw vector, or NULL for a missing value.
  BLOB = list(),
  DATE = structure(double(), class = "Date"),
  # The time of day in seconds since midnight.
  TIME = structure(double(), class = "difftime", units = "secs"),
  TIMESTAMP = structure(double(), class = c("POSIXct", "POSIXt"), tzone = "UTC")
)

# Databases --------------------------------------------------------------------

# The registry of databases, keyed by name.
# Like files on disk, a database outlives the connections to it,
# and all connections that open the same name share the same database.
# The special name ":memory:" gives each connection a private database
# that is not registered, as in SQLite and duckdb.
# A named database stays in the registry after its last session has closed,
# for as long as the R process runs, just as a file stays on disk:
# a later connection to the same name finds the tables it left.
# A private ":memory:" database is held only by its session,
# so it goes away when the session is closed.
kazam_server_databases <- new.env(parent = emptyenv())

# A database is an environment that will hold its tables,
# so that changes made through one session are seen by the others.
kazam_server_new_database <- function() {
  database <- new.env(parent = emptyenv())
  database$tables <- new.env(parent = emptyenv())
  database
}

kazam_server_database <- function(dbname) {
  if (dbname == ":memory:") {
    return(kazam_server_new_database())
  }
  if (!exists(dbname, envir = kazam_server_databases, inherits = FALSE)) {
    assign(dbname, kazam_server_new_database(), envir = kazam_server_databases)
  }
  get(dbname, envir = kazam_server_databases, inherits = FALSE)
}

# Sessions ---------------------------------------------------------------------

# A session is the server side of a connection.
# It points to its database and will hold what belongs to the connection only,
# such as temporary tables and the state of a transaction.
# Clients address a session by its id, a string handed out on opening.
kazam_server_sessions <- new.env(parent = emptyenv())
kazam_server_counter <- new.env(parent = emptyenv())
kazam_server_counter$last <- 0

kazam_server_open_session <- function(dbname) {
  # The server checks its input itself instead of trusting the client,
  # and answers a bad request with an error reply rather than failing.
  if (!is.character(dbname) || length(dbname) != 1 || is.na(dbname)) {
    return(list(
      ok = FALSE,
      message = "The database name must be a single string."
    ))
  }

  kazam_server_counter$last <- kazam_server_counter$last + 1
  id <- paste0("session-", kazam_server_counter$last)

  session <- new.env(parent = emptyenv())
  session$id <- id
  session$dbname <- dbname
  session$database <- kazam_server_database(dbname)
  session$temp_tables <- new.env(parent = emptyenv())
  # The working copies of an open transaction, see "Transactions" below.
  session$transaction <- NULL
  # Prepared statements and their results, see "Statements" below.
  session$statements <- new.env(parent = emptyenv())
  session$last_statement <- 0
  assign(id, session, envir = kazam_server_sessions)

  list(ok = TRUE, session = id)
}

# Whether a session with this id is open, like a ping in a real protocol.
# A session that the server never opened, or has closed, is not open.
# The reply is not an error either way: asking is always allowed.
kazam_server_session_status <- function(session) {
  # An empty id is checked first, because exists("") is an error in R.
  open <- is.character(session) &&
    length(session) == 1 &&
    !is.na(session) &&
    nzchar(session) &&
    exists(session, envir = kazam_server_sessions, inherits = FALSE)
  list(ok = TRUE, open = open)
}

# Ends a session, the server side of disconnecting.
# Removing the session from the registry is all it takes:
# its temporary tables, and a private ":memory:" database,
# are referenced only by the session and are freed with it.
# Closing a session that is not open is not an error,
# so that a client can always clean up.
kazam_server_close_session <- function(session) {
  if (kazam_server_session_status(session)$open) {
    rm(list = session, envir = kazam_server_sessions)
  }
  list(ok = TRUE)
}

# Errors -----------------------------------------------------------------------

# Mistakes in what a client sends, such as invalid SQL or an unknown table,
# are part of normal operation: the server answers them with an error reply.
# They are signalled as conditions of class "kazam_server_error",
# which kazam_server_request() turns into replies.
# Any other R error is a bug in the server and still fails loudly.
kazam_server_error <- function(...) {
  stop(structure(
    class = c("kazam_server_error", "error", "condition"),
    list(message = paste0(...), call = NULL)
  ))
}

# SQL: tokenizer ---------------------------------------------------------------

# The tokenizer splits the text of a statement into tokens,
# the words of the language, so that the parser need not look at characters.
# Each token is a list with
# - `type`: "identifier" (a bare word, which includes keywords such as SELECT),
#   "quoted" (an identifier in double quotes), "number", "string",
#   "blob" (X'0A0B'), "param" (`?` or `$1`), "symbol", or "end";
# - `value`: the text of the token, with quotes removed and escapes resolved;
# - `start`, `end`: the positions of its first and last character in the SQL,
#   used to name unaliased columns after their SQL text and to report errors.
# Keywords are not a separate type: whether a word is a keyword
# depends on where it appears, so the parser decides.
kazam_sql_tokenize <- function(sql) {
  chars <- strsplit(sql, "")[[1]]
  n <- length(chars)

  # Character classes, computed once for the whole statement.
  is_space <- grepl("^[[:space:]]$", chars, perl = TRUE)
  is_digit <- grepl("^[0-9]$", chars)
  is_word_start <- grepl("^[\\p{L}_]$", chars, perl = TRUE)
  is_word <- grepl("^[\\p{L}\\p{N}_]$", chars, perl = TRUE)

  tokens <- list()
  add <- function(type, value, start, end) {
    tokens[[length(tokens) + 1L]] <<- list(
      type = type,
      value = value,
      start = start,
      end = end
    )
  }
  # The position of the last character of a run that starts at `i`.
  run_end <- function(class, i) {
    while (i < n && class[[i + 1L]]) {
      i <- i + 1L
    }
    i
  }
  text <- function(start, end) {
    paste(chars[seq.int(start, length.out = end - start + 1L)], collapse = "")
  }

  i <- 1L
  while (i <= n) {
    ch <- chars[[i]]
    next_ch <- if (i < n) chars[[i + 1L]] else ""

    if (is_space[[i]]) {
      i <- i + 1L
    } else if (ch == "-" && next_ch == "-") {
      # A line comment runs to the end of the line.
      while (i <= n && chars[[i]] != "\n") {
        i <- i + 1L
      }
    } else if (ch == "/" && next_ch == "*") {
      # A block comment runs to the next */.
      j <- i + 2L
      while (j < n && !(chars[[j]] == "*" && chars[[j + 1L]] == "/")) {
        j <- j + 1L
      }
      if (j >= n) {
        kazam_server_error("Unterminated comment at position ", i)
      }
      i <- j + 2L
    } else if (ch %in% c("x", "X") && next_ch == "'") {
      # A blob literal is hexadecimal text in quotes, prefixed with X.
      quoted <- kazam_sql_scan_quoted(chars, i + 1L)
      if (!grepl("^([0-9A-Fa-f]{2})*$", quoted$value)) {
        kazam_server_error("Invalid blob literal: X'", quoted$value, "'")
      }
      add("blob", quoted$value, i, quoted$end)
      i <- quoted$end + 1L
    } else if (is_word_start[[i]]) {
      end <- run_end(is_word, i)
      add("identifier", text(i, end), i, end)
      i <- end + 1L
    } else if (is_digit[[i]] || (ch == "." && next_ch %in% 0:9)) {
      end <- kazam_sql_scan_number(chars, i)
      # A number must not run into a word, as in 1e or 1abc.
      if (end < n && is_word[[end + 1L]]) {
        kazam_server_error(
          "Syntax error at or near \"",
          text(i, run_end(is_word, end + 1L)),
          "\""
        )
      }
      add("number", text(i, end), i, end)
      i <- end + 1L
    } else if (ch == "'") {
      quoted <- kazam_sql_scan_quoted(chars, i)
      add("string", quoted$value, i, quoted$end)
      i <- quoted$end + 1L
    } else if (ch == "\"") {
      quoted <- kazam_sql_scan_quoted(chars, i)
      add("quoted", quoted$value, i, quoted$end)
      i <- quoted$end + 1L
    } else if (ch == "?") {
      # Placeholders are numbered by the parser.
      add("param", "?", i, i)
      i <- i + 1L
    } else if (ch == "$" && next_ch %in% 0:9) {
      end <- run_end(is_digit, i + 1L)
      add("param", text(i, end), i, end)
      i <- end + 1L
    } else if (paste0(ch, next_ch) %in% c("<>", "!=", "<=", ">=", "||", "::")) {
      add("symbol", paste0(ch, next_ch), i, i + 1L)
      i <- i + 2L
    } else if (
      ch %in% c("(", ")", ",", ".", ";", "*", "+", "-", "/", "%", "=", "<", ">")
    ) {
      add("symbol", ch, i, i)
      i <- i + 1L
    } else {
      kazam_server_error("Syntax error at or near \"", ch, "\"")
    }
  }

  add("end", "", n + 1L, n)
  tokens
}

# Scans the quoted text that starts with the quote character at position `i`.
# A quote character is written twice inside the text, as in 'it''s'.
# Returns the text without quotes and the position of the closing quote.
kazam_sql_scan_quoted <- function(chars, i) {
  quote <- chars[[i]]
  n <- length(chars)
  j <- i + 1L
  repeat {
    if (j > n) {
      kazam_server_error("Unterminated quoted text at position ", i)
    }
    if (chars[[j]] == quote) {
      if (j < n && chars[[j + 1L]] == quote) {
        j <- j + 2L
        next
      }
      break
    }
    j <- j + 1L
  }
  text <- paste(chars[seq.int(i + 1L, length.out = j - i - 1L)], collapse = "")
  list(
    value = gsub(strrep(quote, 2), quote, text, fixed = TRUE),
    end = j
  )
}

# Scans a number such as 12, 1.5, .5, or 1e-3 that starts at position `i`,
# and returns the position of its last character.
kazam_sql_scan_number <- function(chars, i) {
  n <- length(chars)
  is_digit <- function(j) j <= n && chars[[j]] %in% 0:9
  skip_digits <- function(j) {
    while (is_digit(j)) {
      j <- j + 1L
    }
    j
  }

  j <- skip_digits(i)
  if (j <= n && chars[[j]] == ".") {
    j <- skip_digits(j + 1L)
  }
  if (j <= n && chars[[j]] %in% c("e", "E")) {
    k <- j + 1L
    if (k <= n && chars[[k]] %in% c("+", "-")) {
      k <- k + 1L
    }
    if (is_digit(k)) {
      j <- skip_digits(k)
    }
  }
  j - 1L
}

# SQL: parser ------------------------------------------------------------------

# The parser turns the tokens into an abstract syntax tree (AST),
# nested lists with a `kind` that the evaluator dispatches on.
# It is a recursive-descent parser: one function per rule of the grammar,
# each consuming the tokens of its rule and calling the functions of its parts.
# The grammar, with [] for optional parts and {} for repetition:
#
#   statement   := (query | create | insert | update | delete | drop) [";"]
#   create      := CREATE [TEMPORARY | TEMP] TABLE name
#                  ("(" name type {"," name type} ")" | AS query)
#   insert      := INSERT INTO name ["(" name {"," name} ")"]
#                  (VALUES row {"," row} | query)
#   row         := "(" expr {"," expr} ")"
#   update      := UPDATE name SET name "=" expr {"," name "=" expr} [WHERE expr]
#   delete      := DELETE FROM name [WHERE expr]
#   drop        := DROP [TEMPORARY] TABLE [IF EXISTS] name
#   query       := select { UNION [ALL] select } [ORDER BY order_item {"," order_item}]
#   order_item  := expr [ASC | DESC]
#   select      := SELECT select_item {"," select_item} [FROM from_item] [WHERE expr]
#   select_item := "*" | name "." "*" | expr [[AS] name]
#   from_item   := (name | "(" query ")") [[AS] name]
#   expr        := and {OR and}
#   and         := not {AND not}
#   not         := NOT not | comparison
#   comparison  := concat { ("=" | "<>" | "!=" | "<" | "<=" | ">" | ">=") concat
#                         | IS [NOT] NULL }
#   concat      := sum {"||" sum}
#   sum         := product {("+" | "-") product}
#   product     := unary {("*" | "/" | "%") unary}
#   unary       := ("-" | "+") unary | postfix
#   postfix     := primary {"::" type}
#   primary     := number | string | blob | NULL | TRUE | FALSE | param
#                | CURRENT_DATE | CURRENT_TIME | CURRENT_TIMESTAMP
#                | CASE [expr] WHEN expr THEN expr {WHEN expr THEN expr} [ELSE expr] END
#                | CAST "(" expr AS type ")" | "(" expr ")" | name ["." name]
#
# The layering of the expression rules encodes operator precedence:
# a rule further down binds tighter, so 1 + 2 * 3 is 1 + (2 * 3).
# The parser state is an environment that holds the tokens and the position.
kazam_sql_parse <- function(sql) {
  p <- new.env(parent = emptyenv())
  p$sql <- sql
  p$tokens <- kazam_sql_tokenize(sql)
  p$pos <- 1L
  p$n_params <- 0L

  ast <- kazam_sql_parse_statement(p)
  kazam_sql_accept_symbol(p, ";")
  if (!kazam_sql_at(p, "end")) {
    kazam_sql_syntax_error(p)
  }
  # The client needs to know how many values to bind before executing.
  ast$n_params <- p$n_params
  ast
}

# Words that end an expression or start a clause,
# and therefore cannot be column names or aliases without double quotes.
# fmt: skip
kazam_sql_reserved <- c(
  "ALL", "AND", "AS", "ASC", "BY", "CASE", "CAST", "DESC", "ELSE", "END",
  "FALSE", "FROM", "IS", "NOT", "NULL", "OR", "ORDER", "SELECT", "THEN",
  "TRUE", "UNION", "WHEN", "WHERE"
)

# Helpers to look at and consume tokens.

kazam_sql_token <- function(p, ahead = 0L) {
  p$tokens[[min(p$pos + ahead, length(p$tokens))]]
}

kazam_sql_advance <- function(p) {
  token <- kazam_sql_token(p)
  p$pos <- p$pos + 1L
  token
}

kazam_sql_at <- function(p, type, value = NULL, ahead = 0L) {
  token <- kazam_sql_token(p, ahead)
  token$type == type && (is.null(value) || token$value %in% value)
}

# Keywords are bare words, matched regardless of case.
kazam_sql_at_keyword <- function(p, keyword) {
  token <- kazam_sql_token(p)
  token$type == "identifier" && toupper(token$value) %in% keyword
}

kazam_sql_accept_keyword <- function(p, keyword) {
  found <- kazam_sql_at_keyword(p, keyword)
  if (found) {
    kazam_sql_advance(p)
  }
  found
}

kazam_sql_expect_keyword <- function(p, keyword) {
  if (!kazam_sql_accept_keyword(p, keyword)) {
    kazam_sql_syntax_error(p)
  }
}

kazam_sql_accept_symbol <- function(p, symbol) {
  found <- kazam_sql_at(p, "symbol", symbol)
  if (found) {
    kazam_sql_advance(p)
  }
  found
}

kazam_sql_expect_symbol <- function(p, symbol) {
  if (!kazam_sql_accept_symbol(p, symbol)) {
    kazam_sql_syntax_error(p)
  }
}

# Like Postgres, the error names the token where parsing stopped.
kazam_sql_syntax_error <- function(p) {
  token <- kazam_sql_token(p)
  if (token$type == "end") {
    kazam_server_error("Syntax error at end of input")
  }
  kazam_server_error(
    "Syntax error at or near \"",
    substring(p$sql, token$start, token$end),
    "\""
  )
}

# The SQL text from token `from` to the token before the current one.
kazam_sql_source <- function(p, from) {
  substring(p$sql, p$tokens[[from]]$start, p$tokens[[p$pos - 1L]]$end)
}

# A name is a bare word that is not reserved, or any text in double quotes.
kazam_sql_at_name <- function(p) {
  kazam_sql_at(p, "quoted") ||
    (kazam_sql_at(p, "identifier") &&
      !kazam_sql_at_keyword(p, kazam_sql_reserved))
}

kazam_sql_parse_name <- function(p) {
  if (!kazam_sql_at_name(p)) {
    kazam_sql_syntax_error(p)
  }
  kazam_sql_advance(p)$value
}

# A table name is a name that is not empty: "" cannot name a table.
kazam_sql_parse_table_name <- function(p) {
  name <- kazam_sql_parse_name(p)
  if (!nzchar(name)) {
    kazam_server_error("A table name must not be empty")
  }
  name
}

# An alias follows AS, or directly follows an expression or a table.
kazam_sql_parse_alias <- function(p) {
  if (kazam_sql_accept_keyword(p, "AS")) {
    if (!kazam_sql_at(p, "identifier") && !kazam_sql_at(p, "quoted")) {
      kazam_sql_syntax_error(p)
    }
    return(kazam_sql_advance(p)$value)
  }
  if (kazam_sql_at_name(p)) {
    return(kazam_sql_advance(p)$value)
  }
  NULL
}

# A type name, one of kazam_server_types, in any case.
# A few names that other databases use for floating-point numbers
# are accepted as aliases of DOUBLE, because DBI's tests use them.
kazam_sql_type_aliases <- c(NUMERIC = "DOUBLE", REAL = "DOUBLE")

kazam_sql_parse_type <- function(p) {
  token <- kazam_sql_advance(p)
  type <- toupper(token$value)
  if (type %in% names(kazam_sql_type_aliases)) {
    type <- kazam_sql_type_aliases[[type]]
  }
  if (token$type != "identifier" || !(type %in% names(kazam_server_types))) {
    kazam_server_error("Unknown type: ", token$value)
  }
  type
}

# Rules of the grammar, from statements down to single values.

# The first word tells what kind of statement follows.
# Each kind has its own `kind` in the AST, which the server dispatches on:
# a "query" returns rows, all other kinds change the database.
kazam_sql_parse_statement <- function(p) {
  if (kazam_sql_at_keyword(p, "CREATE")) {
    return(kazam_sql_parse_create(p))
  }
  if (kazam_sql_at_keyword(p, "INSERT")) {
    return(kazam_sql_parse_insert(p))
  }
  if (kazam_sql_at_keyword(p, "UPDATE")) {
    return(kazam_sql_parse_update(p))
  }
  if (kazam_sql_at_keyword(p, "DELETE")) {
    return(kazam_sql_parse_delete(p))
  }
  if (kazam_sql_at_keyword(p, "DROP")) {
    return(kazam_sql_parse_drop(p))
  }
  if (kazam_sql_at_keyword(p, "BEGIN")) {
    return(kazam_sql_parse_begin(p))
  }
  if (kazam_sql_at_keyword(p, "COMMIT")) {
    return(kazam_sql_parse_commit(p))
  }
  if (kazam_sql_at_keyword(p, "ROLLBACK")) {
    return(kazam_sql_parse_rollback(p))
  }
  kazam_sql_parse_query(p)
}

# A new table gets its columns either from a list of names and types,
# or from the result of a query (CREATE TABLE ... AS SELECT).
kazam_sql_parse_create <- function(p) {
  kazam_sql_expect_keyword(p, "CREATE")
  temporary <- kazam_sql_accept_keyword(p, c("TEMPORARY", "TEMP"))
  kazam_sql_expect_keyword(p, "TABLE")
  name <- kazam_sql_parse_table_name(p)
  create <- list(
    kind = "create",
    name = name,
    temporary = temporary,
    columns = NULL,
    query = NULL
  )

  if (kazam_sql_accept_keyword(p, "AS")) {
    create$query <- kazam_sql_parse_query(p)
    return(create)
  }

  kazam_sql_expect_symbol(p, "(")
  names <- character()
  types <- character()
  repeat {
    names <- c(names, kazam_sql_parse_name(p))
    types <- c(types, kazam_sql_parse_type(p))
    if (!kazam_sql_accept_symbol(p, ",")) break
  }
  kazam_sql_expect_symbol(p, ")")
  create$columns <- list(names = names, types = types)
  create
}

# The values to insert come from a list of rows or from a query.
# Without a list of columns, the values fill all columns of the table in order.
kazam_sql_parse_insert <- function(p) {
  kazam_sql_expect_keyword(p, "INSERT")
  kazam_sql_expect_keyword(p, "INTO")
  insert <- list(
    kind = "insert",
    name = kazam_sql_parse_table_name(p),
    columns = NULL,
    rows = NULL,
    query = NULL
  )

  if (kazam_sql_accept_symbol(p, "(")) {
    columns <- character()
    repeat {
      columns <- c(columns, kazam_sql_parse_name(p))
      if (!kazam_sql_accept_symbol(p, ",")) break
    }
    kazam_sql_expect_symbol(p, ")")
    insert$columns <- columns
  }

  if (kazam_sql_accept_keyword(p, "VALUES")) {
    rows <- list()
    repeat {
      kazam_sql_expect_symbol(p, "(")
      row <- list()
      repeat {
        row[[length(row) + 1L]] <- kazam_sql_parse_expr(p)
        if (!kazam_sql_accept_symbol(p, ",")) break
      }
      kazam_sql_expect_symbol(p, ")")
      rows[[length(rows) + 1L]] <- row
      if (!kazam_sql_accept_symbol(p, ",")) break
    }
    insert$rows <- rows
  } else {
    insert$query <- kazam_sql_parse_query(p)
  }
  insert
}

kazam_sql_parse_update <- function(p) {
  kazam_sql_expect_keyword(p, "UPDATE")
  name <- kazam_sql_parse_table_name(p)
  kazam_sql_expect_keyword(p, "SET")
  assignments <- list()
  repeat {
    column <- kazam_sql_parse_name(p)
    kazam_sql_expect_symbol(p, "=")
    assignments[[length(assignments) + 1L]] <- list(
      column = column,
      expr = kazam_sql_parse_expr(p)
    )
    if (!kazam_sql_accept_symbol(p, ",")) break
  }
  where <- NULL
  if (kazam_sql_accept_keyword(p, "WHERE")) {
    where <- kazam_sql_parse_expr(p)
  }
  list(kind = "update", name = name, assignments = assignments, where = where)
}

kazam_sql_parse_delete <- function(p) {
  kazam_sql_expect_keyword(p, "DELETE")
  kazam_sql_expect_keyword(p, "FROM")
  name <- kazam_sql_parse_table_name(p)
  where <- NULL
  if (kazam_sql_accept_keyword(p, "WHERE")) {
    where <- kazam_sql_parse_expr(p)
  }
  list(kind = "delete", name = name, where = where)
}

# DROP TEMPORARY TABLE, as MySQL writes it, removes only a temporary table.
# IF EXISTS turns a missing table from an error into nothing to do.
kazam_sql_parse_drop <- function(p) {
  kazam_sql_expect_keyword(p, "DROP")
  temporary <- kazam_sql_accept_keyword(p, c("TEMPORARY", "TEMP"))
  kazam_sql_expect_keyword(p, "TABLE")
  if_exists <- kazam_sql_accept_keyword(p, "IF")
  if (if_exists) {
    kazam_sql_expect_keyword(p, "EXISTS")
  }
  list(
    kind = "drop",
    name = kazam_sql_parse_table_name(p),
    temporary = temporary,
    if_exists = if_exists
  )
}

# BEGIN starts a transaction, see "Transactions" below.
# The optional TRANSACTION, as in BEGIN TRANSACTION, changes nothing.
# Transactions are SQL statements, not operations of their own in the protocol,
# as in Postgres, SQLite, and duckdb: the client sends them like any statement.
kazam_sql_parse_begin <- function(p) {
  kazam_sql_expect_keyword(p, "BEGIN")
  kazam_sql_accept_keyword(p, "TRANSACTION")
  list(kind = "begin")
}

# COMMIT ends the transaction and publishes its changes, see "Transactions".
kazam_sql_parse_commit <- function(p) {
  kazam_sql_expect_keyword(p, "COMMIT")
  kazam_sql_accept_keyword(p, "TRANSACTION")
  list(kind = "commit")
}

# ROLLBACK ends the transaction and discards its changes, see "Transactions".
kazam_sql_parse_rollback <- function(p) {
  kazam_sql_expect_keyword(p, "ROLLBACK")
  kazam_sql_accept_keyword(p, "TRANSACTION")
  list(kind = "rollback")
}

kazam_sql_parse_query <- function(p) {
  cores <- list(kazam_sql_parse_select(p))
  all <- logical()
  while (kazam_sql_accept_keyword(p, "UNION")) {
    all <- c(all, kazam_sql_accept_keyword(p, "ALL"))
    cores[[length(cores) + 1L]] <- kazam_sql_parse_select(p)
  }

  # ORDER BY applies to the result of the whole UNION.
  order_by <- list()
  if (kazam_sql_accept_keyword(p, "ORDER")) {
    kazam_sql_expect_keyword(p, "BY")
    repeat {
      expr <- kazam_sql_parse_expr(p)
      descending <- kazam_sql_accept_keyword(p, "DESC")
      if (!descending) {
        kazam_sql_accept_keyword(p, "ASC")
      }
      order_by[[length(order_by) + 1L]] <- list(
        expr = expr,
        descending = descending
      )
      if (!kazam_sql_accept_symbol(p, ",")) break
    }
  }

  list(kind = "query", cores = cores, all = all, order_by = order_by)
}

kazam_sql_parse_select <- function(p) {
  kazam_sql_expect_keyword(p, "SELECT")
  items <- list()
  repeat {
    items[[length(items) + 1L]] <- kazam_sql_parse_select_item(p)
    if (!kazam_sql_accept_symbol(p, ",")) break
  }

  from <- NULL
  if (kazam_sql_accept_keyword(p, "FROM")) {
    from <- kazam_sql_parse_from(p)
  }
  if (
    is.null(from) && any(vapply(items, function(item) item$star, logical(1)))
  ) {
    kazam_server_error("SELECT * needs a FROM clause")
  }
  where <- NULL
  if (kazam_sql_accept_keyword(p, "WHERE")) {
    where <- kazam_sql_parse_expr(p)
  }

  list(kind = "select", items = items, from = from, where = where)
}

kazam_sql_parse_select_item <- function(p) {
  if (kazam_sql_accept_symbol(p, "*")) {
    return(list(star = TRUE, table = NULL))
  }
  if (
    kazam_sql_at_name(p) &&
      kazam_sql_at(p, "symbol", ".", ahead = 1L) &&
      kazam_sql_at(p, "symbol", "*", ahead = 2L)
  ) {
    table <- kazam_sql_advance(p)$value
    p$pos <- p$pos + 2L
    return(list(star = TRUE, table = table))
  }

  from <- p$pos
  expr <- kazam_sql_parse_expr(p)
  # Without an alias, a column keeps its name,
  # and any other expression is named after its SQL text, as in duckdb.
  name <- if (expr$kind == "column") expr$name else kazam_sql_source(p, from)
  alias <- kazam_sql_parse_alias(p)
  if (!is.null(alias)) {
    name <- alias
  }
  list(star = FALSE, expr = expr, name = name)
}

kazam_sql_parse_from <- function(p) {
  if (kazam_sql_accept_symbol(p, "(")) {
    from <- list(kind = "subquery", query = kazam_sql_parse_query(p))
    kazam_sql_expect_symbol(p, ")")
    from$alias <- kazam_sql_parse_alias(p)
  } else {
    name <- kazam_sql_parse_table_name(p)
    from <- list(kind = "table", name = name)
    # A table can be referred to by its name unless it has an alias.
    alias <- kazam_sql_parse_alias(p)
    from$alias <- if (is.null(alias)) name else alias
  }
  from
}

kazam_sql_parse_expr <- function(p) {
  kazam_sql_parse_or(p)
}

kazam_sql_binary <- function(op, left, right) {
  list(kind = "binary", op = op, left = left, right = right)
}

kazam_sql_parse_or <- function(p) {
  left <- kazam_sql_parse_and(p)
  while (kazam_sql_accept_keyword(p, "OR")) {
    left <- kazam_sql_binary("OR", left, kazam_sql_parse_and(p))
  }
  left
}

kazam_sql_parse_and <- function(p) {
  left <- kazam_sql_parse_not(p)
  while (kazam_sql_accept_keyword(p, "AND")) {
    left <- kazam_sql_binary("AND", left, kazam_sql_parse_not(p))
  }
  left
}

kazam_sql_parse_not <- function(p) {
  if (kazam_sql_accept_keyword(p, "NOT")) {
    return(list(kind = "not", arg = kazam_sql_parse_not(p)))
  }
  kazam_sql_parse_comparison(p)
}

kazam_sql_parse_comparison <- function(p) {
  left <- kazam_sql_parse_concat(p)
  repeat {
    if (kazam_sql_at(p, "symbol", c("=", "<>", "!=", "<", "<=", ">", ">="))) {
      op <- kazam_sql_advance(p)$value
      if (op == "!=") {
        op <- "<>"
      }
      left <- kazam_sql_binary(op, left, kazam_sql_parse_concat(p))
    } else if (kazam_sql_accept_keyword(p, "IS")) {
      negate <- kazam_sql_accept_keyword(p, "NOT")
      kazam_sql_expect_keyword(p, "NULL")
      left <- list(kind = "is_null", arg = left, negate = negate)
    } else {
      break
    }
  }
  left
}

kazam_sql_parse_concat <- function(p) {
  left <- kazam_sql_parse_sum(p)
  while (kazam_sql_accept_symbol(p, "||")) {
    left <- kazam_sql_binary("||", left, kazam_sql_parse_sum(p))
  }
  left
}

kazam_sql_parse_sum <- function(p) {
  left <- kazam_sql_parse_product(p)
  while (kazam_sql_at(p, "symbol", c("+", "-"))) {
    op <- kazam_sql_advance(p)$value
    left <- kazam_sql_binary(op, left, kazam_sql_parse_product(p))
  }
  left
}

kazam_sql_parse_product <- function(p) {
  left <- kazam_sql_parse_unary(p)
  while (kazam_sql_at(p, "symbol", c("*", "/", "%"))) {
    op <- kazam_sql_advance(p)$value
    left <- kazam_sql_binary(op, left, kazam_sql_parse_unary(p))
  }
  left
}

kazam_sql_parse_unary <- function(p) {
  if (kazam_sql_accept_symbol(p, "-")) {
    return(list(kind = "negate", arg = kazam_sql_parse_unary(p)))
  }
  if (kazam_sql_accept_symbol(p, "+")) {
    return(kazam_sql_parse_unary(p))
  }
  kazam_sql_parse_postfix(p)
}

# `x::type` is the short form of CAST(x AS type), as in Postgres and duckdb.
kazam_sql_parse_postfix <- function(p) {
  expr <- kazam_sql_parse_primary(p)
  while (kazam_sql_accept_symbol(p, "::")) {
    expr <- list(kind = "cast", arg = expr, type = kazam_sql_parse_type(p))
  }
  expr
}

kazam_sql_parse_primary <- function(p) {
  token <- kazam_sql_token(p)
  switch(
    token$type,
    number = {
      kazam_sql_advance(p)
      kazam_sql_number_literal(token$value)
    },
    string = {
      kazam_sql_advance(p)
      kazam_sql_literal("VARCHAR", token$value)
    },
    blob = {
      kazam_sql_advance(p)
      kazam_sql_literal("BLOB", list(kazam_sql_hex_to_raw(token$value)))
    },
    param = {
      kazam_sql_advance(p)
      kazam_sql_parse_param(p, token$value)
    },
    quoted = kazam_sql_parse_column(p),
    symbol = {
      if (!kazam_sql_accept_symbol(p, "(")) {
        kazam_sql_syntax_error(p)
      }
      expr <- kazam_sql_parse_expr(p)
      kazam_sql_expect_symbol(p, ")")
      expr
    },
    identifier = kazam_sql_parse_word(p),
    kazam_sql_syntax_error(p)
  )
}

# A bare word in an expression is a keyword, or else a column name.
kazam_sql_parse_word <- function(p) {
  word <- toupper(kazam_sql_token(p)$value)
  if (word %in% c("NULL", "TRUE", "FALSE")) {
    kazam_sql_advance(p)
    if (word == "NULL") {
      # NULL has no type of its own: it takes the type of what it meets.
      return(kazam_sql_literal("NULL", NA))
    }
    return(kazam_sql_literal("BOOLEAN", word == "TRUE"))
  }
  if (word %in% c("CURRENT_DATE", "CURRENT_TIME", "CURRENT_TIMESTAMP")) {
    kazam_sql_advance(p)
    return(list(kind = "current", type = sub("CURRENT_", "", word)))
  }
  if (word == "CASE") {
    return(kazam_sql_parse_case(p))
  }
  if (word == "CAST") {
    kazam_sql_advance(p)
    kazam_sql_expect_symbol(p, "(")
    arg <- kazam_sql_parse_expr(p)
    kazam_sql_expect_keyword(p, "AS")
    type <- kazam_sql_parse_type(p)
    kazam_sql_expect_symbol(p, ")")
    return(list(kind = "cast", arg = arg, type = type))
  }
  if (kazam_sql_at(p, "symbol", "(", ahead = 1L)) {
    kazam_server_error("Unknown function: ", kazam_sql_token(p)$value)
  }
  kazam_sql_parse_column(p)
}

# A column, optionally qualified with the name or alias of its table.
kazam_sql_parse_column <- function(p) {
  name <- kazam_sql_parse_name(p)
  table <- NULL
  if (kazam_sql_accept_symbol(p, ".")) {
    table <- name
    name <- kazam_sql_parse_name(p)
  }
  list(kind = "column", table = table, name = name)
}

kazam_sql_parse_case <- function(p) {
  kazam_sql_expect_keyword(p, "CASE")
  # In the "simple" form, CASE x WHEN 1 THEN ..., each WHEN is compared to x.
  operand <- NULL
  if (!kazam_sql_at_keyword(p, "WHEN")) {
    operand <- kazam_sql_parse_expr(p)
  }
  whens <- list()
  while (kazam_sql_accept_keyword(p, "WHEN")) {
    condition <- kazam_sql_parse_expr(p)
    kazam_sql_expect_keyword(p, "THEN")
    whens[[length(whens) + 1L]] <- list(
      condition = condition,
      result = kazam_sql_parse_expr(p)
    )
  }
  if (length(whens) == 0) {
    kazam_sql_syntax_error(p)
  }
  otherwise <- NULL
  if (kazam_sql_accept_keyword(p, "ELSE")) {
    otherwise <- kazam_sql_parse_expr(p)
  }
  kazam_sql_expect_keyword(p, "END")
  list(kind = "case", operand = operand, whens = whens, otherwise = otherwise)
}

# `?` placeholders are numbered from left to right, `$n` ones explicitly.
# The statement needs as many values as the highest number.
kazam_sql_parse_param <- function(p, text) {
  if (text == "?") {
    index <- p$n_params + 1L
  } else {
    # Read as a double first: a huge number does not fit into an integer.
    index <- as.numeric(substring(text, 2))
    if (index < 1 || index > 9999) {
      kazam_server_error("Invalid parameter number: ", text)
    }
    index <- as.integer(index)
  }
  p$n_params <- max(p$n_params, index)
  list(kind = "param", index = index)
}

# Hexadecimal text, two digits per byte, to a raw vector.
kazam_sql_hex_to_raw <- function(hex) {
  if (!nzchar(hex)) {
    return(raw())
  }
  starts <- seq_len(nchar(hex) %/% 2) * 2L - 1L
  as.raw(strtoi(substring(hex, starts, starts + 1L), 16L))
}

# A literal is a typed value of length one, see "SQL: values" below.
kazam_sql_literal <- function(type, value) {
  list(kind = "literal", type = type, value = kazam_sql_column(type, value))
}

# Whole numbers are INTEGER if they fit into 32 bits, else BIGINT;
# numbers with a decimal point or an exponent are DOUBLE.
kazam_sql_number_literal <- function(text) {
  value <- as.numeric(text)
  if (!grepl("^[0-9]+$", text)) {
    return(kazam_sql_literal("DOUBLE", value))
  }
  if (value <= .Machine$integer.max) {
    return(kazam_sql_literal("INTEGER", value))
  }
  kazam_sql_literal("BIGINT", value)
}

# SQL: values ------------------------------------------------------------------

# The evaluator works on whole columns at once, as R does:
# a typed value is a list with a `type` from kazam_server_types
# and a `value`, an R vector with one element per row,
# stored as the prototype in kazam_server_types prescribes.
# The extra type "NULL" stands for a column of untyped NULLs, stored as logical NA,
# such as the literal NULL, which adapts to the type of whatever it meets.
# A relation, the input and the output of a query, is a list of columns:
# - `names`: the column names;
# - `tables`: for each column, the table or alias it can be qualified with, or NA;
# - `types`: the column types;
# - `columns`: a list of R vectors;
# - `nrow`: the number of rows, needed because a relation may have no columns.
# Tables are stored in the same form, see "Catalog" below.

# Gives a vector the storage and the attributes of a Kazam type.
kazam_sql_column <- function(type, x) {
  if (type == "NULL") {
    return(as.logical(x))
  }
  proto <- kazam_server_types[[type]]
  if (is.list(proto)) {
    return(as.list(x))
  }
  storage.mode(x) <- storage.mode(proto)
  attributes(x) <- attributes(proto)
  x
}

# Missing values are NA, or NULL in a list of blobs.
kazam_sql_is_missing <- function(x) {
  if (is.list(x)) {
    return(vapply(x, is.null, logical(1)))
  }
  is.na(x)
}

kazam_sql_numeric_types <- c("INTEGER", "BIGINT", "DOUBLE")

# The type that two values are converted to before they are compared or combined,
# for example in `=`, in the branches of CASE, or in the columns of a UNION.
# A comparison reads text compared with a number as a DOUBLE,
# so that '10' > 9 compares numbers.
kazam_sql_common_type <- function(a, b, comparison = FALSE) {
  if (a == b || b == "NULL") {
    return(a)
  }
  if (a == "NULL") {
    return(b)
  }
  numeric <- kazam_sql_numeric_types
  if (a %in% numeric && b %in% numeric) {
    # The wider of the two, in the order of kazam_sql_numeric_types.
    return(numeric[max(match(c(a, b), numeric))])
  }
  if (all(c(a, b) %in% c("BOOLEAN", numeric))) {
    # A BOOLEAN that meets a number counts as 0 or 1, as in duckdb,
    # so that TRUE = 1 is true: DBI writes logical literals as 1 and 0.
    return(setdiff(c(a, b), "BOOLEAN"))
  }
  if (all(c(a, b) %in% c(numeric, "VARCHAR"))) {
    # A comparison reads the text as a DOUBLE, whatever the type of the number,
    # so that '1.4' = 1 is false and '3000000000' > 5 is true.
    # Otherwise, numbers combined with text become text,
    # as in a UNION of 1 and 'a'.
    return(if (comparison) "DOUBLE" else "VARCHAR")
  }
  # Other types read text as their own,
  # so that '2020-01-01' compares to a DATE.
  if (a == "VARCHAR") {
    return(b)
  }
  if (b == "VARCHAR") {
    return(a)
  }
  if (all(c(a, b) %in% c("DATE", "TIMESTAMP"))) {
    return("TIMESTAMP")
  }
  kazam_server_error("Cannot combine ", a, " and ", b)
}

# Converts a typed value to another type, for CAST and for comparisons.
# Returns the converted R vector.
kazam_sql_cast <- function(v, to) {
  from <- v$type
  x <- v$value
  if (from == to) {
    return(x)
  }
  if (from == "NULL") {
    missing <- if (to == "BLOB") {
      vector("list", length(x))
    } else {
      rep(NA, length(x))
    }
    return(kazam_sql_column(to, missing))
  }
  if (from == "VARCHAR") {
    return(kazam_sql_column(to, kazam_sql_parse_text(x, to)))
  }
  if (to == "VARCHAR") {
    return(kazam_sql_format_text(x, from))
  }
  numbers <- c("BOOLEAN", kazam_sql_numeric_types)
  if (from %in% numbers && to %in% numbers) {
    return(kazam_sql_column(to, kazam_sql_convert_number(as.double(x), to)))
  }
  # Dates count days and timestamps count seconds since 1970-01-01,
  # and a time counts seconds since midnight.
  seconds_per_day <- 86400
  if (from == "TIMESTAMP" && to == "DATE") {
    return(kazam_sql_column(to, floor(as.double(x) / seconds_per_day)))
  }
  if (from == "DATE" && to == "TIMESTAMP") {
    return(kazam_sql_column(to, as.double(x) * seconds_per_day))
  }
  if (from == "TIMESTAMP" && to == "TIME") {
    return(kazam_sql_column(to, as.double(x) %% seconds_per_day))
  }
  kazam_server_error("Cannot cast ", from, " to ", to)
}

# Converts doubles to one of the number types, or to BOOLEAN.
kazam_sql_convert_number <- function(x, to) {
  switch(
    to,
    BOOLEAN = x != 0,
    INTEGER = {
      x <- kazam_sql_round(x)
      if (any(abs(x) > .Machine$integer.max, na.rm = TRUE)) {
        kazam_server_error(
          "Out of range for INTEGER: ",
          x[which(abs(x) > .Machine$integer.max)[[1]]]
        )
      }
      as.integer(x)
    },
    BIGINT = kazam_sql_round(x),
    DOUBLE = x
  )
}

# Rounds halves away from zero, as duckdb and Postgres do,
# while R's round() rounds halves to even.
# Adding 0.5 before rounding down would be off for the largest double below 0.5,
# so the fraction is compared instead.
# Infinite values stay as they are, so that casting them to INTEGER
# reports them as out of range.
kazam_sql_round <- function(x) {
  r <- trunc(x)
  d <- abs(x - r)
  r + sign(x) * (!is.na(d) & d >= 0.5)
}

# Reads text as a value of another type.
# Text that cannot be read is an error, as in other databases,
# rather than silently becoming NULL.
kazam_sql_parse_text <- function(x, to) {
  text <- trimws(x)
  value <- switch(
    to,
    BOOLEAN = unname(c(
      true = TRUE,
      t = TRUE,
      "1" = TRUE,
      false = FALSE,
      f = FALSE,
      "0" = FALSE
    )[tolower(text)]),
    INTEGER = ,
    BIGINT = ,
    DOUBLE = kazam_sql_convert_number(suppressWarnings(as.numeric(text)), to),
    DATE = kazam_sql_parse_date(text),
    TIME = kazam_sql_parse_time(text),
    TIMESTAMP = kazam_sql_parse_timestamp(text),
    BLOB = kazam_sql_parse_blob(x)
  )
  failed <- kazam_sql_is_missing(value) & !is.na(x)
  if (any(failed)) {
    kazam_server_error("Cannot convert '", x[failed][[1]], "' to ", to)
  }
  value
}

# 'YYYY-MM-DD' to days since 1970-01-01.
kazam_sql_parse_date <- function(text) {
  ok <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", text)
  days <- rep(NA_real_, length(text))
  days[ok] <- as.numeric(as.Date(text[ok], format = "%Y-%m-%d"))
  days
}

# 'HH:MM[:SS[.fff]]' to seconds since midnight.
kazam_sql_parse_time <- function(text) {
  ok <- grepl("^[0-9]{1,2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]*)?)?$", text)
  seconds <- rep(NA_real_, length(text))
  seconds[ok] <- vapply(
    strsplit(text[ok], ":", fixed = TRUE),
    function(parts) {
      parts <- as.numeric(parts)
      # Hours up to 24, but only 24:00:00 for the end of a day;
      # minutes and seconds up to 59.
      if (
        parts[[1]] > 24 ||
          any(parts[-1] >= 60) ||
          (parts[[1]] == 24 && any(parts[-1] > 0))
      ) {
        return(NA_real_)
      }
      sum(parts * c(3600, 60, 1)[seq_along(parts)])
    },
    numeric(1)
  )
  seconds
}

# 'YYYY-MM-DD[ HH:MM:SS[.fff]][+HH[:MM]]' to seconds since 1970-01-01 UTC.
# Without an offset, the time is in UTC.
kazam_sql_parse_timestamp <- function(text) {
  pattern <- "^([0-9-]+)(?:[ T]([0-9:.]+))?(Z|[+-][0-9]{2}(?::?[0-9]{2})?)?$"
  matches <- regmatches(text, regexec(pattern, text, perl = TRUE))
  vapply(
    matches,
    function(parts) {
      if (length(parts) == 0) {
        return(NA_real_)
      }
      seconds <- kazam_sql_parse_date(parts[[2]]) * 86400
      if (nzchar(parts[[3]])) {
        seconds <- seconds + kazam_sql_parse_time(parts[[3]])
      }
      offset <- gsub(":", "", parts[[4]])
      if (nchar(offset) >= 3) {
        sign <- if (substr(offset, 1, 1) == "-") -1 else 1
        hours <- as.numeric(substr(offset, 2, 3))
        minutes <- if (nchar(offset) == 5) {
          as.numeric(substr(offset, 4, 5))
        } else {
          0
        }
        seconds <- seconds - sign * (hours * 3600 + minutes * 60)
      }
      seconds
    },
    numeric(1)
  )
}

# Text to bytes, as in duckdb: `\xHH` stands for the byte HH,
# any other character for its bytes in UTF-8.
kazam_sql_parse_blob <- function(x) {
  lapply(x, function(text) {
    if (is.na(text)) {
      return(NULL)
    }
    escape <- "\\\\x[0-9A-Fa-f]{2}"
    pieces <- regmatches(text, gregexpr(escape, text), invert = NA)[[1]]
    bytes <- lapply(pieces, function(piece) {
      if (grepl(paste0("^", escape, "$"), piece)) {
        as.raw(strtoi(substring(piece, 3), 16L))
      } else {
        charToRaw(enc2utf8(piece))
      }
    })
    do.call(c, c(list(raw()), bytes))
  })
}

# Writes values of any type as text.
kazam_sql_format_text <- function(x, from) {
  text <- switch(
    from,
    BOOLEAN = ifelse(x, "true", "false"),
    INTEGER = ,
    DOUBLE = as.character(x),
    BIGINT = formatC(x, format = "f", digits = 0),
    DATE = kazam_sql_format_date(as.double(x)),
    TIME = kazam_sql_format_time(as.double(x)),
    TIMESTAMP = paste(
      kazam_sql_format_date(floor(as.double(x) / 86400)),
      kazam_sql_format_time(as.double(x) %% 86400)
    ),
    BLOB = vapply(
      x,
      function(bytes) {
        paste0("\\x", toupper(as.character(bytes)), collapse = "")
      },
      character(1)
    )
  )
  text <- as.character(text)
  text[kazam_sql_is_missing(x)] <- NA
  text
}

# Days since 1970-01-01 as 'YYYY-MM-DD', with four digits for the year,
# also before the year 1000, which format() would write with fewer.
kazam_sql_format_date <- function(days) {
  date <- as.POSIXlt(as.Date(days, origin = "1970-01-01"), tz = "UTC")
  sprintf("%04d-%02d-%02d", date$year + 1900L, date$mon + 1L, date$mday)
}

# Seconds since midnight as 'HH:MM:SS', with fractional seconds if any.
kazam_sql_format_time <- function(seconds) {
  whole <- floor(seconds)
  text <- sprintf(
    "%02d:%02d:%02d",
    as.integer(whole %/% 3600),
    as.integer(whole %% 3600 %/% 60),
    as.integer(whole %% 60)
  )
  fraction <- seconds - whole
  has_fraction <- !is.na(fraction) & fraction > 0
  text[has_fraction] <- paste0(
    text[has_fraction],
    sub("0+$", "", substring(sprintf("%.6f", fraction[has_fraction]), 2))
  )
  text
}

# SQL: evaluator ---------------------------------------------------------------

# The evaluator computes the result of a query, a relation, from its AST.
# The context `ctx` is a list with
# - `session`: the session, to look up tables;
# - `params`: the values bound to placeholders, a list of typed values
#   of length one, one row of a batch (see kazam_server_bind());
# - `now`: the time of execution, the same for all of a statement;
# - `rel`: the relation whose rows an expression is evaluated for.

# A query is one or more SELECTs combined with UNION, then sorted.
kazam_sql_eval_query <- function(query, ctx) {
  rel <- kazam_sql_eval_select(query$cores[[1]], ctx)
  for (k in seq_along(query$all)) {
    rel <- kazam_sql_union(
      rel,
      kazam_sql_eval_select(query$cores[[k + 1L]], ctx)
    )
    # UNION without ALL removes duplicate rows.
    if (!query$all[[k]]) {
      rel <- kazam_sql_distinct(rel)
    }
  }
  if (length(query$order_by) > 0) {
    rel <- kazam_sql_order(rel, query$order_by, ctx)
  }
  rel
}

# A SELECT without FROM computes its expressions once, for a single row.
kazam_sql_one_row <- function() {
  list(
    names = character(),
    tables = character(),
    types = character(),
    columns = list(),
    nrow = 1L
  )
}

kazam_sql_eval_select <- function(select, ctx) {
  rel <- if (is.null(select$from)) {
    kazam_sql_one_row()
  } else {
    kazam_sql_eval_from(select$from, ctx)
  }

  # WHERE keeps the rows for which the condition is TRUE, not FALSE or NULL.
  if (!is.null(select$where)) {
    ctx$rel <- rel
    condition <- kazam_sql_eval(select$where, ctx)
    kazam_sql_check_boolean(condition, "WHERE")
    rel <- kazam_sql_slice(rel, which(condition$value))
  }

  ctx$rel <- rel
  names <- character()
  types <- character()
  columns <- list()
  for (item in select$items) {
    if (item$star) {
      j <- seq_along(rel$names)
      if (!is.null(item$table)) {
        j <- which(tolower(rel$tables) %in% tolower(item$table))
        if (length(j) == 0) {
          kazam_server_error("Table not found in FROM: ", item$table)
        }
      }
      names <- c(names, rel$names[j])
      types <- c(types, rel$types[j])
      columns <- c(columns, rel$columns[j])
    } else {
      v <- kazam_sql_eval(item$expr, ctx)
      names <- c(names, item$name)
      types <- c(types, v$type)
      columns <- c(columns, list(v$value))
    }
  }

  list(
    names = names,
    tables = rep(NA_character_, length(names)),
    types = types,
    columns = columns,
    nrow = rel$nrow
  )
}

# The columns of a table or subquery can be qualified with its alias.
kazam_sql_eval_from <- function(from, ctx) {
  rel <- switch(
    from$kind,
    table = kazam_server_find_table(ctx$session, from$name),
    subquery = kazam_sql_eval_query(from$query, ctx)
  )
  alias <- if (is.null(from$alias)) NA_character_ else from$alias
  rel$tables <- rep(alias, length(rel$names))
  rel
}

kazam_sql_slice <- function(rel, rows) {
  rel$columns <- lapply(rel$columns, `[`, rows)
  rel$nrow <- length(rows)
  rel
}

# Stacks the rows of two relations, converting each column to a common type.
kazam_sql_union <- function(a, b) {
  if (length(a$names) != length(b$names)) {
    kazam_server_error(
      "Each SELECT in a UNION must have the same number of columns"
    )
  }
  types <- vapply(
    seq_along(a$types),
    function(j) kazam_sql_common_type(a$types[[j]], b$types[[j]]),
    character(1)
  )
  columns <- lapply(seq_along(types), function(j) {
    x <- kazam_sql_cast(
      list(type = a$types[[j]], value = a$columns[[j]]),
      types[[j]]
    )
    y <- kazam_sql_cast(
      list(type = b$types[[j]], value = b$columns[[j]]),
      types[[j]]
    )
    kazam_sql_column(types[[j]], c(unclass(x), unclass(y)))
  })
  list(
    names = a$names,
    tables = a$tables,
    types = types,
    columns = columns,
    nrow = a$nrow + b$nrow
  )
}

# Keeps the first of rows that are equal in all columns,
# comparing their text representation, with NULLs equal to each other.
kazam_sql_distinct <- function(rel) {
  keys <- lapply(seq_along(rel$columns), function(j) {
    text <- kazam_sql_cast(
      list(type = rel$types[[j]], value = rel$columns[[j]]),
      "VARCHAR"
    )
    ifelse(is.na(text), "NULL", paste0("'", text))
  })
  key <- do.call(paste, c(keys, sep = "\r"))
  kazam_sql_slice(rel, which(!duplicated(key)))
}

# ORDER BY sorts by expressions over the output columns, or by column numbers.
# NULLs come last, as in duckdb.
kazam_sql_order <- function(rel, order_by, ctx) {
  ctx$rel <- rel
  keys <- lapply(order_by, function(item) {
    expr <- item$expr
    if (expr$kind == "literal" && expr$type == "INTEGER") {
      j <- expr$value
      if (j < 1 || j > length(rel$names)) {
        kazam_server_error(
          "ORDER BY position ",
          j,
          " is not in the select list"
        )
      }
      v <- list(type = rel$types[[j]], value = rel$columns[[j]])
    } else {
      v <- kazam_sql_eval(expr, ctx)
    }
    if (v$type == "BLOB") {
      kazam_server_error("Cannot sort BLOB values")
    }
    # Text sorts by bytes (in UTF-8), as in duckdb, whatever the locale:
    # method = "radix" below compares strings in the C locale.
    as.vector(unclass(v$value))
  })
  descending <- vapply(order_by, function(item) item$descending, logical(1))
  rows <- do.call(
    order,
    c(keys, list(decreasing = descending, method = "radix", na.last = TRUE))
  )
  kazam_sql_slice(rel, rows)
}

# Expressions evaluate to typed values with one element per row of `ctx$rel`.
kazam_sql_eval <- function(expr, ctx) {
  n <- ctx$rel$nrow
  switch(
    expr$kind,
    literal = list(type = expr$type, value = expr$value[rep(1L, n)]),
    column = kazam_sql_eval_column(expr, ctx$rel),
    param = kazam_sql_eval_param(expr, ctx),
    current = kazam_sql_eval_current(expr, ctx),
    negate = kazam_sql_eval_negate(expr, ctx),
    binary = kazam_sql_eval_binary(expr, ctx),
    not = {
      arg <- kazam_sql_eval(expr$arg, ctx)
      kazam_sql_check_boolean(arg, "NOT")
      list(type = "BOOLEAN", value = !as.logical(arg$value))
    },
    is_null = {
      missing <- kazam_sql_is_missing(kazam_sql_eval(expr$arg, ctx)$value)
      list(type = "BOOLEAN", value = if (expr$negate) !missing else missing)
    },
    case = kazam_sql_eval_case(expr, ctx),
    cast = {
      arg <- kazam_sql_eval(expr$arg, ctx)
      list(type = expr$type, value = kazam_sql_cast(arg, expr$type))
    }
  )
}

# Column names are matched exactly, or else regardless of case, as in duckdb.
kazam_sql_eval_column <- function(expr, rel) {
  candidates <- seq_along(rel$names)
  label <- expr$name
  if (!is.null(expr$table)) {
    candidates <- candidates[tolower(rel$tables) %in% tolower(expr$table)]
    label <- paste0(expr$table, ".", expr$name)
  }
  j <- candidates[rel$names[candidates] == expr$name]
  if (length(j) == 0) {
    j <- candidates[tolower(rel$names[candidates]) == tolower(expr$name)]
  }
  if (length(j) == 0) {
    kazam_server_error("Column not found: ", label)
  }
  if (length(j) > 1) {
    kazam_server_error("Ambiguous column name: ", label)
  }
  list(type = rel$types[[j]], value = rel$columns[[j]])
}

kazam_sql_eval_param <- function(expr, ctx) {
  if (expr$index > length(ctx$params) || is.null(ctx$params[[expr$index]])) {
    kazam_server_error("No value bound to parameter $", expr$index)
  }
  param <- ctx$params[[expr$index]]
  list(type = param$type, value = param$value[rep(1L, ctx$rel$nrow)])
}

# The clock of the server runs in UTC, like its TIMESTAMP type.
kazam_sql_eval_current <- function(expr, ctx) {
  seconds <- as.double(ctx$now)
  value <- switch(
    expr$type,
    DATE = floor(seconds / 86400),
    TIME = seconds %% 86400,
    TIMESTAMP = seconds
  )
  list(
    type = expr$type,
    value = kazam_sql_column(expr$type, value)[rep(1L, ctx$rel$nrow)]
  )
}

kazam_sql_check_boolean <- function(v, where) {
  if (!(v$type %in% c("BOOLEAN", "NULL"))) {
    kazam_server_error(
      "The argument of ",
      where,
      " must be BOOLEAN, not ",
      v$type
    )
  }
}

kazam_sql_check_number <- function(v, op) {
  if (!(v$type %in% c(kazam_sql_numeric_types, "NULL"))) {
    kazam_server_error("The operator ", op, " needs numbers, not ", v$type)
  }
}

kazam_sql_eval_negate <- function(expr, ctx) {
  arg <- kazam_sql_eval(expr$arg, ctx)
  kazam_sql_check_number(arg, "-")
  list(
    type = arg$type,
    value = kazam_sql_column(arg$type, -as.double(arg$value))
  )
}

kazam_sql_eval_binary <- function(expr, ctx) {
  op <- expr$op
  left <- kazam_sql_eval(expr$left, ctx)
  right <- kazam_sql_eval(expr$right, ctx)

  if (op %in% c("AND", "OR")) {
    kazam_sql_check_boolean(left, op)
    kazam_sql_check_boolean(right, op)
    # R's & and | follow the same three-valued logic as SQL:
    # NULL AND FALSE is FALSE, NULL AND TRUE is NULL.
    x <- as.logical(left$value)
    y <- as.logical(right$value)
    value <- if (op == "AND") x & y else x | y
    return(list(type = "BOOLEAN", value = value))
  }

  if (op == "||") {
    x <- kazam_sql_cast(left, "VARCHAR")
    y <- kazam_sql_cast(right, "VARCHAR")
    value <- paste0(x, y)
    value[is.na(x) | is.na(y)] <- NA
    return(list(type = "VARCHAR", value = value))
  }

  if (op %in% c("+", "-", "*", "/", "%")) {
    return(kazam_sql_eval_arithmetic(op, left, right))
  }

  kazam_sql_eval_comparison(op, left, right)
}

# Arithmetic on numbers: the result has the wider of the two types,
# except that `/` always divides exactly, giving a DOUBLE.
kazam_sql_eval_arithmetic <- function(op, left, right) {
  kazam_sql_check_number(left, op)
  kazam_sql_check_number(right, op)
  type <- kazam_sql_common_type(left$type, right$type)
  if (type == "NULL") {
    type <- "INTEGER"
  }
  if (op == "/") {
    type <- "DOUBLE"
  }

  x <- as.double(left$value)
  y <- as.double(right$value)
  value <- switch(
    op,
    "+" = x + y,
    "-" = x - y,
    "*" = x * y,
    "/" = x / y,
    # The remainder takes the sign of the dividend, as in C and in SQL.
    "%" = x - trunc(x / y) * y
  )
  # Division by zero gives NULL, as in duckdb.
  if (op %in% c("/", "%")) {
    value[!is.na(y) & y == 0] <- NA
  }
  if (type == "INTEGER") {
    value <- kazam_sql_convert_number(value, "INTEGER")
  }
  list(type = type, value = kazam_sql_column(type, value))
}

kazam_sql_eval_comparison <- function(op, left, right) {
  type <- kazam_sql_common_type(left$type, right$type, comparison = TRUE)
  x <- kazam_sql_cast(left, type)
  y <- kazam_sql_cast(right, type)

  if (type == "BLOB") {
    if (!(op %in% c("=", "<>"))) {
      kazam_server_error("BLOB values can only be compared with = and <>")
    }
    value <- vapply(
      seq_along(x),
      function(i) {
        if (is.null(x[[i]]) || is.null(y[[i]])) {
          NA
        } else {
          identical(x[[i]], y[[i]])
        }
      },
      logical(1)
    )
    return(list(type = "BOOLEAN", value = if (op == "=") value else !value))
  }

  # Missing values propagate, so that NULL = NULL is NULL, as SQL requires.
  x <- unclass(x)
  y <- unclass(y)
  value <- switch(
    op,
    "=" = x == y,
    "<>" = x != y,
    "<" = x < y,
    "<=" = x <= y,
    ">" = x > y,
    ">=" = x >= y
  )
  list(type = "BOOLEAN", value = as.logical(value))
}

# CASE takes, for each row, the result of the first WHEN whose condition is TRUE,
# or the ELSE result, which is NULL if omitted.
# All branches are evaluated for all rows, then combined.
kazam_sql_eval_case <- function(expr, ctx) {
  n <- ctx$rel$nrow
  otherwise <- if (is.null(expr$otherwise)) {
    list(type = "NULL", value = rep(NA, n))
  } else {
    kazam_sql_eval(expr$otherwise, ctx)
  }
  results <- lapply(expr$whens, function(when) kazam_sql_eval(when$result, ctx))
  type <- Reduce(
    kazam_sql_common_type,
    lapply(c(results, list(otherwise)), function(v) v$type)
  )

  operand <- if (!is.null(expr$operand)) kazam_sql_eval(expr$operand, ctx)
  value <- kazam_sql_cast(otherwise, type)
  decided <- rep(FALSE, n)
  for (i in seq_along(expr$whens)) {
    condition <- kazam_sql_eval(expr$whens[[i]]$condition, ctx)
    if (!is.null(operand)) {
      condition <- kazam_sql_eval_comparison("=", operand, condition)
    }
    kazam_sql_check_boolean(condition, "WHEN")
    take <- !decided & condition$value %in% TRUE
    value[take] <- kazam_sql_cast(results[[i]], type)[take]
    decided <- decided | take
  }
  list(type = type, value = value)
}

# Catalog ----------------------------------------------------------------------

# Tables are stored as relations (see "SQL: values" above), by name,
# in an environment: a database's `tables` for tables that all sessions share,
# a session's `temp_tables` for temporary tables that only the session sees.
# Table names are case-insensitive, as in duckdb, quoted or not:
# "Name", NAME, and name all find the same table.
# CREATE TABLE refuses a name that differs from an existing one only in case,
# so a name matches at most one table of a scope.
# A relation is an ordinary R list: replacing the stored table
# does not change a copy that the result of an earlier query still holds.

# The environments that can hold a table of this name, in the order searched:
# a temporary table hides a database table of the same name.
kazam_server_table_scopes <- function(session, temporary = FALSE) {
  scopes <- list(kazam_server_scope(session, temporary = TRUE))
  if (!temporary) {
    scopes <- c(scopes, list(kazam_server_scope(session, temporary = FALSE)))
  }
  Filter(is.environment, scopes)
}

# The environment that holds the session's temporary tables,
# or the tables of the database that all sessions share.
# Inside a transaction, both are the session's working copies,
# see "Transactions" below: every statement reads and writes them,
# so the session sees its own changes, and no other session does.
kazam_server_scope <- function(session, temporary) {
  scopes <- session$transaction
  if (is.null(scopes)) {
    scopes <- list(temp = session$temp_tables, shared = session$database$tables)
  }
  if (temporary) scopes$temp else scopes$shared
}

# The name under which one scope stores the table, or NULL.
# Within a scope, the names are compared regardless of case;
# an exact match is tried first only because it is the cheapest lookup.
kazam_server_table_key <- function(tables, name) {
  if (!nzchar(name)) {
    return(NULL)
  }
  if (exists(name, envir = tables, inherits = FALSE)) {
    return(name)
  }
  keys <- ls(tables, all.names = TRUE)
  keys <- keys[tolower(keys) == tolower(name)]
  if (length(keys) == 0) {
    return(NULL)
  }
  keys[[1]]
}

# Where the table is stored: the environment and the name in it,
# or NULL if there is no such table.
# The scopes are searched in order, each regardless of case,
# so a temporary table shadows a shared table whose name differs only in case,
# even if the shared one matches the name exactly.
kazam_server_locate_table <- function(session, name, temporary = FALSE) {
  for (tables in kazam_server_table_scopes(session, temporary)) {
    key <- kazam_server_table_key(tables, name)
    if (!is.null(key)) {
      return(list(home = tables, name = key))
    }
  }
  NULL
}

# Looks up a table by name: temporary tables of the session first,
# then the tables of the database.
kazam_server_find_table <- function(session, name) {
  location <- kazam_server_locate_table(session, name)
  if (is.null(location)) {
    kazam_server_error("Table not found: ", name)
  }
  get(location$name, envir = location$home, inherits = FALSE)
}

# The names of the tables that a session sees, as stored:
# its temporary tables, then the tables of the database.
# Names are case-insensitive, so a temporary table hides
# a database table whose name differs only in case;
# the hidden table cannot be reached and is not listed.
# Like the catalog queries of a real server
# (sqlite_master in SQLite, information_schema in duckdb),
# this reads the catalog, not the tables themselves.
kazam_server_tables <- function(session) {
  session <- kazam_server_session(session)
  names <- character()
  for (tables in kazam_server_table_scopes(session)) {
    keys <- ls(tables, all.names = TRUE)
    names <- c(names, keys[!(tolower(keys) %in% tolower(names))])
  }
  list(ok = TRUE, tables = names)
}

# Whether the session sees a table of that name,
# found the same way as statements find tables.
kazam_server_table_exists <- function(session, name) {
  session <- kazam_server_session(session)
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    kazam_server_error("A table name must be a single string.")
  }
  list(ok = TRUE, exists = !is.null(kazam_server_locate_table(session, name)))
}

# The column names of a table, as stored and in order,
# found the same way as statements find tables.
# Like a catalog query (PRAGMA table_info in SQLite), this reads only
# the table's description, not its rows.
kazam_server_table_columns <- function(session, name) {
  session <- kazam_server_session(session)
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    kazam_server_error("A table name must be a single string.")
  }
  rel <- kazam_server_find_table(session, name)
  list(ok = TRUE, names = rel$names, types = rel$types)
}

# Stores a table, replacing any previous version.
# Stored tables carry no qualifiers: a query sets its own when it reads them.
kazam_server_store_table <- function(home, name, rel) {
  rel$tables <- rep(NA_character_, length(rel$names))
  assign(name, rel, envir = home)
}

# SQL: statements --------------------------------------------------------------

# Statements other than queries change the database instead of returning rows.
# Each one returns the number of rows it affected,
# which clients can ask for after executing it.

kazam_sql_eval_statement <- function(ast, ctx) {
  switch(
    ast$kind,
    create = kazam_sql_eval_create(ast, ctx),
    insert = kazam_sql_eval_insert(ast, ctx),
    update = kazam_sql_eval_update(ast, ctx),
    delete = kazam_sql_eval_delete(ast, ctx),
    drop = kazam_sql_eval_drop(ast, ctx),
    begin = kazam_server_begin(ctx$session),
    commit = kazam_server_commit(ctx$session),
    rollback = kazam_server_rollback(ctx$session)
  )
}

# An empty table with the given columns.
kazam_sql_empty_table <- function(names, types) {
  list(
    names = names,
    tables = rep(NA_character_, length(names)),
    types = types,
    columns = lapply(types, function(type) kazam_server_types[[type]]),
    nrow = 0L
  )
}

# A temporary table goes into the session, any other table into the database,
# where all sessions see it.
# A temporary table may have the name of a database table, which it then hides.
kazam_sql_eval_create <- function(ast, ctx) {
  home <- kazam_server_scope(ctx$session, ast$temporary)
  if (!is.null(kazam_server_table_key(home, ast$name))) {
    kazam_server_error("Table already exists: ", ast$name)
  }

  if (is.null(ast$query)) {
    rel <- kazam_sql_empty_table(ast$columns$names, ast$columns$types)
  } else {
    rel <- kazam_sql_eval_query(ast$query, ctx)
    # A column of untyped NULLs gets a type, as in the result of a query.
    rel$types[rel$types == "NULL"] <- "BOOLEAN"
  }
  # Column names are matched regardless of case,
  # so names that differ only in case would be ambiguous.
  duplicated <- rel$names[duplicated(tolower(rel$names))]
  if (length(duplicated) > 0) {
    kazam_server_error("Duplicate column name: ", duplicated[[1]])
  }

  kazam_server_store_table(home, ast$name, rel)
  # CREATE TABLE ... AS SELECT inserts the rows of the query.
  rel$nrow
}

# The table that a statement changes, together with where it is stored.
kazam_sql_target_table <- function(session, name) {
  location <- kazam_server_locate_table(session, name)
  if (is.null(location)) {
    kazam_server_error("Table not found: ", name)
  }
  location$rel <- get(location$name, envir = location$home, inherits = FALSE)
  location
}

# The position of a column of a table, matched like column references
# in expressions: exactly, or else regardless of case.
kazam_sql_column_index <- function(rel, name) {
  j <- which(rel$names == name)
  if (length(j) == 0) {
    j <- which(tolower(rel$names) == tolower(name))
  }
  if (length(j) != 1) {
    kazam_server_error("Column not found: ", name)
  }
  j
}

# INSERT appends rows. Each value is converted to the type of its column,
# the same conversion that CAST performs, so that the text '2020-01-01'
# becomes a DATE in a DATE column, and 1 becomes TRUE in a BOOLEAN column.
# Columns that are not listed get NULL.
kazam_sql_eval_insert <- function(ast, ctx) {
  target <- kazam_sql_target_table(ctx$session, ast$name)
  rel <- target$rel

  j <- seq_along(rel$names)
  if (!is.null(ast$columns)) {
    j <- vapply(ast$columns, kazam_sql_column_index, integer(1), rel = rel)
    if (anyDuplicated(j)) {
      kazam_server_error(
        "Column listed twice in INSERT: ",
        ast$columns[duplicated(j)][[1]]
      )
    }
  }
  types <- rel$types[j]

  values <- if (is.null(ast$query)) {
    kazam_sql_eval_values(ast$rows, types, ctx)
  } else {
    kazam_sql_eval_insert_query(ast$query, types, ctx)
  }
  n <- values$nrow

  # Every column of the table grows by `n` rows: by the new values,
  # or by NULLs for the columns that the statement does not list.
  for (k in seq_along(rel$names)) {
    add <- if (k %in% j) {
      values$columns[[match(k, j)]]
    } else {
      kazam_sql_cast(list(type = "NULL", value = rep(NA, n)), rel$types[[k]])
    }
    rel$columns[[k]] <- kazam_sql_column(
      rel$types[[k]],
      c(unclass(rel$columns[[k]]), unclass(add))
    )
  }
  rel$nrow <- rel$nrow + n

  kazam_server_store_table(target$home, target$name, rel)
  n
}

# A row of VALUES must have one value for each target column.
kazam_sql_check_column_count <- function(n_values, types) {
  if (n_values != length(types)) {
    kazam_server_error(
      "INSERT has ",
      n_values,
      " values but ",
      length(types),
      " target columns"
    )
  }
}

# Evaluates the rows of VALUES, which may hold any expressions,
# into one column per target type.
# Converting value by value would be slow for long lists of rows:
# instead, the values of a column that share a type are combined,
# then converted together.
kazam_sql_eval_values <- function(rows, types, ctx) {
  ctx$rel <- kazam_sql_one_row()
  for (row in rows) {
    kazam_sql_check_column_count(length(row), types)
  }
  columns <- lapply(seq_along(types), function(j) {
    cells <- lapply(rows, function(row) kazam_sql_eval(row[[j]], ctx))
    cell_types <- vapply(cells, function(v) v$type, character(1))
    column <- kazam_sql_cast(
      list(type = "NULL", value = rep(NA, length(rows))),
      types[[j]]
    )
    for (type in unique(cell_types)) {
      i <- which(cell_types == type)
      x <- do.call(c, lapply(cells[i], function(v) unclass(v$value)))
      v <- list(type = type, value = kazam_sql_column(type, x))
      column[i] <- kazam_sql_cast(v, types[[j]])
    }
    column
  })
  list(columns = columns, nrow = length(rows))
}

# INSERT ... SELECT converts the columns of the query to the target types.
kazam_sql_eval_insert_query <- function(query, types, ctx) {
  rel <- kazam_sql_eval_query(query, ctx)
  kazam_sql_check_column_count(length(rel$names), types)
  columns <- lapply(seq_along(types), function(j) {
    v <- list(type = rel$types[[j]], value = rel$columns[[j]])
    kazam_sql_cast(v, types[[j]])
  })
  list(columns = columns, nrow = rel$nrow)
}

# The rows of a table for which the WHERE condition is TRUE, all without one.
kazam_sql_where_rows <- function(where, rel, ctx) {
  if (is.null(where)) {
    return(seq_len(rel$nrow))
  }
  ctx$rel <- rel
  condition <- kazam_sql_eval(where, ctx)
  kazam_sql_check_boolean(condition, "WHERE")
  which(condition$value)
}

# The columns of a table can be qualified with its name in WHERE and SET.
kazam_sql_qualify <- function(rel, name) {
  rel$tables <- rep(name, length(rel$names))
  rel
}

# UPDATE computes all new values from the old row, as SQL requires:
# in SET a = b, b = a, the two columns swap.
kazam_sql_eval_update <- function(ast, ctx) {
  target <- kazam_sql_target_table(ctx$session, ast$name)
  rel <- kazam_sql_qualify(target$rel, ast$name)
  rows <- kazam_sql_where_rows(ast$where, rel, ctx)

  # The new values are computed for the matching rows only,
  # so that a row that WHERE excludes cannot make a conversion fail.
  ctx$rel <- kazam_sql_slice(rel, rows)
  updated <- rel
  for (assignment in ast$assignments) {
    j <- kazam_sql_column_index(rel, assignment$column)
    v <- kazam_sql_eval(assignment$expr, ctx)
    updated$columns[[j]][rows] <- kazam_sql_cast(v, rel$types[[j]])
  }

  kazam_server_store_table(target$home, target$name, updated)
  length(rows)
}

kazam_sql_eval_delete <- function(ast, ctx) {
  target <- kazam_sql_target_table(ctx$session, ast$name)
  rel <- kazam_sql_qualify(target$rel, ast$name)
  rows <- kazam_sql_where_rows(ast$where, rel, ctx)

  kept <- setdiff(seq_len(rel$nrow), rows)
  kazam_server_store_table(target$home, target$name, kazam_sql_slice(rel, kept))
  length(rows)
}

kazam_sql_eval_drop <- function(ast, ctx) {
  location <- kazam_server_locate_table(ctx$session, ast$name, ast$temporary)
  if (is.null(location)) {
    if (ast$if_exists) {
      return(0L)
    }
    kazam_server_error("Table not found: ", ast$name)
  }
  rm(list = location$name, envir = location$home)
  0L
}

# Transactions -----------------------------------------------------------------

# A transaction groups the statements of a session:
# other sessions see none of its changes until COMMIT publishes them,
# and ROLLBACK undoes them all.
# Kazam gives each transaction a private working copy of the tables:
# BEGIN copies the session's temporary tables and the database's tables
# into new environments, and kazam_server_scope() hands these out
# instead of the originals for as long as the transaction lasts.
# Copying is cheap: an environment holds references to the relations,
# and R copies a relation only when a statement changes it (copy-on-write),
# so the copy shares every table that the transaction does not touch.
# The transaction never writes to the originals,
# so ROLLBACK only needs to discard the working copies.
# COMMIT replaces the session's temporary tables by their working copy
# and writes the shared tables that the transaction changed, created, or dropped
# into the database, where the other sessions see them, see kazam_server_commit().
# To tell what changed, BEGIN also keeps the list of shared tables it copied.
# This list, like the working copy, keeps the shared tables as of BEGIN
# alive in memory for as long as the transaction is open,
# even after other sessions have replaced them.
# A table that other sessions changed meanwhile is overwritten only
# if the transaction changed it too (the last commit wins, without conflicts).
# Closing the session drops an open transaction, like a ROLLBACK.
# The working copies also isolate the transaction from other sessions:
# it keeps seeing the tables as they were at BEGIN (snapshot isolation).
# Transactions do not nest: BEGIN inside a transaction is an error,
# as the DBI specification requires.

# Starts a transaction for the session; the statement affects no rows.
kazam_server_begin <- function(session) {
  if (!is.null(session$transaction)) {
    kazam_server_error("A transaction is already active.")
  }
  shared <- as.list(session$database$tables, all.names = TRUE)
  session$transaction <- list(
    temp = kazam_server_copy_tables(session$temp_tables),
    shared = list2env(shared, envir = new.env(parent = emptyenv())),
    snapshot = shared
  )
  0L
}

# Ends the transaction of the session and publishes its changes;
# the statement affects no rows.
# A shared table counts as changed if its relation is no longer identical
# to the one copied at BEGIN: a table that no statement changed
# is still the very same object, which identical() recognizes at once.
# Changed and new tables overwrite what is in the database now,
# and tables that the transaction dropped are removed,
# even if another session changed them in the meantime (last commit wins).
# Tables the transaction did not touch keep the other sessions' changes.
# Names are matched regardless of case, like everywhere else:
# if another session created "x" while this transaction created "X",
# "X" replaces "x" instead of standing next to it.
kazam_server_commit <- function(session) {
  transaction <- session$transaction
  if (is.null(transaction)) {
    kazam_server_error("No transaction is active.")
  }
  database <- session$database$tables
  snapshot <- transaction$snapshot
  # Drops come first: a transaction that dropped "y" and then created "Y"
  # must end up with "Y", which removing "y" afterwards would delete again.
  dropped <- setdiff(names(snapshot), ls(transaction$shared, all.names = TRUE))
  for (name in dropped) {
    kazam_server_remove_table(database, name)
  }
  for (name in ls(transaction$shared, all.names = TRUE)) {
    relation <- get(name, envir = transaction$shared, inherits = FALSE)
    if (!identical(relation, snapshot[[name]])) {
      kazam_server_remove_table(database, name)
      assign(name, relation, envir = database)
    }
  }
  # Temporary tables belong to this session alone, so the working copy
  # simply replaces them.
  session$temp_tables <- transaction$temp
  session$transaction <- NULL
  0L
}

# Removes the table from one scope, whatever the case of its stored name;
# does nothing if there is no such table.
kazam_server_remove_table <- function(tables, name) {
  key <- kazam_server_table_key(tables, name)
  if (!is.null(key)) {
    rm(list = key, envir = tables)
  }
}

# Ends the transaction of the session and discards its changes;
# the statement affects no rows.
# The transaction never wrote to the originals,
# so dropping the working copies is all it takes.
kazam_server_rollback <- function(session) {
  if (is.null(session$transaction)) {
    kazam_server_error("No transaction is active.")
  }
  session$transaction <- NULL
  0L
}

# Whether the session has an open transaction.
kazam_server_transaction_status <- function(session) {
  session <- kazam_server_session(session)
  list(ok = TRUE, active = !is.null(session$transaction))
}

# A new environment with the same tables, sharing the relations.
kazam_server_copy_tables <- function(tables) {
  list2env(
    as.list(tables, all.names = TRUE),
    envir = new.env(parent = emptyenv())
  )
}

# Statements -------------------------------------------------------------------

# The session that a request is sent for; any other id is an error.
kazam_server_session <- function(session) {
  if (!kazam_server_session_status(session)$open) {
    kazam_server_error("The session is not open.")
  }
  get(session, envir = kazam_server_sessions, inherits = FALSE)
}

# A prepared statement is parsed once and can then be executed.
# Like a real server, Kazam keeps statements and their results in the session
# and hands out an id, so that the client can fetch the rows in chunks
# instead of receiving the whole result at once.
kazam_server_prepare <- function(session, sql) {
  session <- kazam_server_session(session)
  if (!is.character(sql) || length(sql) != 1 || is.na(sql)) {
    kazam_server_error("The SQL must be a single string.")
  }
  ast <- kazam_sql_parse(sql)

  session$last_statement <- session$last_statement + 1
  id <- paste0("statement-", session$last_statement)
  statement <- new.env(parent = emptyenv())
  statement$id <- id
  statement$sql <- sql
  statement$ast <- ast
  # The values bound to the placeholders, see kazam_server_bind().
  statement$batch <- NULL
  statement$result <- NULL
  assign(id, statement, envir = session$statements)

  list(ok = TRUE, statement = id, n_params = ast$n_params)
}

kazam_server_statement <- function(session, statement) {
  if (
    !is.character(statement) ||
      length(statement) != 1 ||
      is.na(statement) ||
      !nzchar(statement) ||
      !exists(statement, envir = session$statements, inherits = FALSE)
  ) {
    kazam_server_error("Unknown statement: ", statement)
  }
  get(statement, envir = session$statements, inherits = FALSE)
}

# Binding stores values for the placeholders of a statement,
# to be used when it is executed next.
# Like executemany() in DB-API drivers or a batch in JDBC,
# a whole batch of rows of values is sent at once:
# `params` is a list with one typed value per placeholder, see "SQL: values",
# each with one element per row of the batch, all of the same length.
# Executing runs the statement once for each row, see kazam_server_execute().
# Like executemany() in RSQLite, a batch is not atomic:
# if a row fails, the rows before it have already changed the database.
# Binding forgets any previous result: the statement must be executed again.
kazam_server_bind <- function(session, statement, params) {
  session <- kazam_server_session(session)
  statement <- kazam_server_statement(session, statement)
  n_params <- statement$ast$n_params
  if (!is.list(params) || length(params) != n_params) {
    kazam_server_error(
      "The statement needs ",
      n_params,
      " values, not ",
      length(params)
    )
  }
  params <- lapply(params, function(param) {
    if (
      !is.list(param) ||
        !is.character(param$type) ||
        length(param$type) != 1 ||
        !(param$type %in% names(kazam_server_types))
    ) {
      kazam_server_error("A bound value must have a known type.")
    }
    list(type = param$type, value = kazam_sql_column(param$type, param$value))
  })
  nrow <- unique(vapply(params, function(v) length(v$value), integer(1)))
  if (length(nrow) > 1) {
    kazam_server_error("All bound values must have the same length.")
  }

  statement$batch <- list(
    params = params,
    nrow = if (n_params > 0) nrow else 1L
  )
  statement$result <- NULL
  list(ok = TRUE)
}

# Executing a query evaluates it and keeps the result, a relation,
# as a cursor positioned before the first row.
# Executing any other statement changes the database and keeps an empty result,
# without columns or rows, so that fetching from it is not an error.
# The reply describes the columns of the result, like the RowDescription
# message in the Postgres protocol, and tells how many rows the statement
# affected and whether the result is complete, like CommandComplete:
# a query has affected no rows, and its rows are yet to be fetched.
# With a batch of bound values, the statement runs once per row of the batch:
# the rows of the results of a query are stacked, as with UNION ALL,
# and the rows affected by any other statement are added up.
kazam_server_execute <- function(session, statement) {
  session <- kazam_server_session(session)
  statement <- kazam_server_statement(session, statement)

  ctx <- list(session = session, params = NULL, now = Sys.time())
  is_query <- statement$ast$kind == "query"
  batch <- statement$batch
  runs <- if (is.null(batch)) 1L else seq_len(batch$nrow)
  results <- vector("list", length(runs))
  rows_affected <- 0L
  for (i in runs) {
    if (!is.null(batch)) {
      ctx$params <- kazam_server_batch_row(batch, i)
    }
    if (is_query) {
      results[[i]] <- kazam_sql_eval_query(statement$ast, ctx)
    } else {
      rows_affected <- rows_affected +
        as.integer(kazam_sql_eval_statement(statement$ast, ctx))
    }
  }

  if (is_query) {
    if (length(runs) == 0) {
      # An empty batch still needs the columns of the result:
      # the query runs once with NULL for every value, and the rows are dropped.
      ctx$params <- kazam_server_batch_row(batch, NA_integer_)
      result <- kazam_sql_slice(
        kazam_sql_eval_query(statement$ast, ctx),
        integer()
      )
    } else {
      result <- kazam_sql_stack(results)
    }
    # A column of NULLs has no type of its own; clients see it as BOOLEAN,
    # the type of NA in R.
    result$types[result$types == "NULL"] <- "BOOLEAN"
  } else {
    result <- kazam_sql_empty_table(character(), character())
  }

  statement$result <- result
  statement$position <- 0L
  statement$rows_affected <- rows_affected
  list(
    ok = TRUE,
    columns = list(names = result$names, types = result$types),
    rows_affected = rows_affected,
    completed = !is_query
  )
}

# Stacks the rows of the results of a batch, like a UNION ALL of all of them.
# The results usually share their types, but a column may differ,
# for example NULL in one result and INTEGER in another:
# the common type of each column is found first,
# so that each column is converted and combined only once.
kazam_sql_stack <- function(results) {
  first <- results[[1]]
  columns <- lapply(seq_along(first$names), function(j) {
    types <- vapply(results, function(r) r$types[[j]], character(1))
    type <- Reduce(kazam_sql_common_type, types)
    parts <- lapply(results, function(r) {
      unclass(kazam_sql_cast(
        list(type = r$types[[j]], value = r$columns[[j]]),
        type
      ))
    })
    list(type = type, value = kazam_sql_column(type, do.call(c, parts)))
  })
  first$types <- vapply(columns, function(v) v$type, character(1))
  first$columns <- lapply(columns, function(v) v$value)
  first$nrow <- as.integer(sum(vapply(results, function(r) r$nrow, numeric(1))))
  first
}

# The values of row `i` of a batch, as the evaluator expects them:
# a list of typed values of length one, one per placeholder.
kazam_server_batch_row <- function(batch, i) {
  lapply(batch$params, function(param) {
    list(type = param$type, value = param$value[i])
  })
}

# Sends the next `n` rows of an executed statement and advances its cursor,
# like the DataRow messages after an Execute with a row limit in Postgres.
# A negative `n` asks for all remaining rows.
# Once all rows have been sent, further requests get zero rows, not an error.
# The reply carries the columns as R vectors in the storage of
# kazam_server_types, and whether the cursor has reached the end.
kazam_server_fetch <- function(session, statement, n) {
  session <- kazam_server_session(session)
  statement <- kazam_server_statement(session, statement)
  result <- statement$result
  if (is.null(result)) {
    kazam_server_error("The statement has not been executed.")
  }
  if (!is.numeric(n) || length(n) != 1 || is.na(n)) {
    kazam_server_error("The number of rows must be a single number.")
  }

  remaining <- result$nrow - statement$position
  if (n < 0 || n > remaining) {
    n <- remaining
  }
  rows <- statement$position + seq_len(n)
  statement$position <- statement$position + as.integer(n)

  chunk <- kazam_sql_slice(result, rows)
  list(
    ok = TRUE,
    columns = chunk$columns,
    nrow = chunk$nrow,
    completed = statement$position >= result$nrow
  )
}

# Moves the cursor of an executed statement back by `n` rows,
# like MOVE BACKWARD in Postgres, so that the next fetch sends them again.
kazam_server_move_back <- function(session, statement, n) {
  session <- kazam_server_session(session)
  statement <- kazam_server_statement(session, statement)
  if (is.null(statement$result)) {
    kazam_server_error("The statement has not been executed.")
  }
  if (
    !is.numeric(n) ||
      length(n) != 1 ||
      !isTRUE(n >= 0 && n <= statement$position)
  ) {
    kazam_server_error("Can only move back over rows that have been sent.")
  }
  statement$position <- statement$position - as.integer(n)
  list(ok = TRUE)
}

# Forgets a statement and its result.
# Like closing a session, finalizing twice is not an error.
kazam_server_finalize <- function(session, statement) {
  session <- kazam_server_session(session)
  if (
    is.character(statement) &&
      length(statement) == 1 &&
      !is.na(statement) &&
      nzchar(statement) &&
      exists(statement, envir = session$statements, inherits = FALSE)
  ) {
    rm(list = statement, envir = session$statements)
  }
  list(ok = TRUE)
}

# Wire protocol ----------------------------------------------------------------

# The single entry point of the server.
# `session` is the id of the session that sends the request;
# requests that do not depend on a session,
# such as "types", "server_version", and "open_session",
# accept NULL.
# Every reply carries `ok`, and an error reply also carries `message`,
# so that the client decides how to report errors.
# Errors in what the client sent, signalled with kazam_server_error(),
# become error replies; see "Errors" above.
kazam_server_request <- function(session, request) {
  tryCatch(
    switch(
      request$op,
      types = list(ok = TRUE, types = names(kazam_server_types)),
      server_version = list(ok = TRUE, version = kazam_server_version),
      open_session = kazam_server_open_session(request$dbname),
      session_status = kazam_server_session_status(session),
      close_session = kazam_server_close_session(session),
      prepare = kazam_server_prepare(session, request$sql),
      bind = kazam_server_bind(session, request$statement, request$params),
      execute = kazam_server_execute(session, request$statement),
      fetch = kazam_server_fetch(session, request$statement, request$n),
      move_back = kazam_server_move_back(session, request$statement, request$n),
      finalize = kazam_server_finalize(session, request$statement),
      transaction_status = kazam_server_transaction_status(session),
      tables = kazam_server_tables(session),
      table_exists = kazam_server_table_exists(session, request$name),
      table_columns = kazam_server_table_columns(session, request$name),
      list(ok = FALSE, message = paste0("Unknown request: ", request$op))
    ),
    kazam_server_error = function(e) {
      list(ok = FALSE, message = conditionMessage(e))
    }
  )
}
