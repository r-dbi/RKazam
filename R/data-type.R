# Maps an R object to the SQL type used for storing it.
# The store is SQLite, which has only a handful of storage classes,
# so this mapping is deliberately coarse.
# Dates, times, and time differences are stored as numbers,
# the same way as the values that are bound to queries (see `dbBind()`).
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

  if (is.factor(obj)) {
    return("TEXT")
  }
  if (inherits(obj, c("Date", "POSIXt", "difftime"))) {
    return("REAL")
  }
  if (inherits(obj, "blob") || is.list(obj)) {
    return("BLOB")
  }

  switch(typeof(obj),
    logical = "INTEGER",
    integer = "INTEGER",
    double = "REAL",
    character = "TEXT",
    raw = "BLOB",
    stop("Unsupported type: ", paste(class(obj), collapse = "/"), call. = FALSE)
  )
}
