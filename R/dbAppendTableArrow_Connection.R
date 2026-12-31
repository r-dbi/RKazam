#' @rdname DBI
#' @usage NULL
dbAppendTableArrow_KazamConnection <- function(conn, name, value, ...) {
  # DBI's method would convert 64-bit integers to doubles without a warning.
  # It reads one batch at a time, though, which a back end for large data needs:
  # here, the whole stream becomes one data frame.
  value <- glue_arrow_data(value)

  # An Arrow dictionary is only a way to store text,
  # so its conversion needs no warning, unlike a factor in dbAppendTable().
  is_factor <- vapply(value, is.factor, logical(1))
  value[is_factor] <- lapply(value[is_factor], as.character)

  dbAppendTable(conn, name, value, ...)
}
#' @rdname DBI
#' @export
setMethod("dbAppendTableArrow", "KazamConnection", dbAppendTableArrow_KazamConnection)
