# Maps an R object to the SQL type used for storing it.
# The store is DuckDB, which has dedicated types
# for logical values, dates, times, timestamps, and blobs.
kazam_data_type <- function(obj) {
  if (is.null(obj)) {
    stop("Can't map `NULL` to an SQL data type.", call. = FALSE)
  }
  if (is.data.frame(obj)) {
    return(vapply(obj, kazam_data_type, character(1)))
  }

  # As-is objects map to the same type as their unwrapped counterparts
  if (inherits(obj, "AsIs")) {
    class(obj) <- setdiff(class(obj), "AsIs")
  }

  # Factors are stored as strings, like character vectors
  if (is.factor(obj)) {
    return("VARCHAR")
  }
  # 64-bit integers are stored as doubles in R
  if (inherits(obj, "integer64")) {
    return("BIGINT")
  }
  if (inherits(obj, "Date")) {
    return("DATE")
  }
  if (inherits(obj, "POSIXt")) {
    return("TIMESTAMP")
  }
  # The store binds time differences as intervals, not as times of day
  if (inherits(obj, "difftime")) {
    return("INTERVAL")
  }
  if (inherits(obj, "blob") || is.list(obj)) {
    return("BLOB")
  }

  switch(typeof(obj),
    logical = "BOOLEAN",
    integer = "INTEGER",
    double = "DOUBLE",
    character = "VARCHAR",
    raw = "BLOB",
    stop("Unsupported type: ", paste(class(obj), collapse = "/"), call. = FALSE)
  )
}
