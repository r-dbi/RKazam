#' @rdname DBI
#' @usage NULL
dbAppendTable_KazamConnection <- function(conn, name, value, ..., row.names = NULL) {
  # FIXME: Remove when parameterized binding is implemented

  if (!is.null(row.names)) {
    stop("Can't pass `row.names` to `dbAppendTable()`", call. = FALSE)
  }
  stopifnot(is.data.frame(value))

  # Kazam has no type for factors: they are stored as text,
  # and come back as character, so DBI asks for a warning.
  is_factor <- vapply(value, is.factor, logical(1))
  if (any(is_factor)) {
    warning("Factors converted to character.", call. = FALSE)
    value[is_factor] <- lapply(value[is_factor], as.character)
  }

  query <- sqlAppendTable(
    con = conn,
    table = name,
    values = value,
    row.names = row.names,
    ...
  )
  dbExecute(conn, query)
}
#' @rdname DBI
#' @export
setMethod("dbAppendTable", signature("KazamConnection"), dbAppendTable_KazamConnection)
