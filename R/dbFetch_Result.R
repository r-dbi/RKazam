#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetch_KazamResult <- function(res, n = -1, ...) {
  #
  # FOR IMPLEMENTERS:
  #
  # If you are interfacing against a native database library,
  # consider copying and adapting Db*.cpp and Db*.h from r-dbi/RPostgres.
  # These classes help growing a data frame whose number of rows
  # may be unknown at the beginning.
  # Similar code is in r-dbi/odbc.
  #
  inner <- kazam_inner(res)

  # A missing number means an arbitrary number of rows, we return all remaining rows.
  # Only logical and numeric `NA` qualify, not `NA_character_`.
  if ((is.numeric(n) || is.logical(n)) && length(n) == 1L && is.na(n)) {
    n <- -1
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < -1 || (is.finite(n) && n != trunc(n))) {
    stop("`n` must be a whole number greater or equal to -1, or `Inf`.", call. = FALSE)
  }

  if (res@state$is_statement) {
    warning("Statements don't return data, use `dbSendQuery()` for queries.", call. = FALSE)
    return(data.frame())
  }

  # `Inf` means all remaining rows, like -1
  if (is.infinite(n)) {
    n <- -1
  }
  # The store does the actual work.
  # This is where a back end converts the native data to R.
  out <- DBI::dbFetch(inner, n = n)
  out <- kazam_convert_bigint(out, res@connection@bigint)
  res@state$rows_fetched <- res@state$rows_fetched + nrow(out)
  out
}
#' @rdname DBI
#' @export
setMethod("dbFetch", "KazamResult", dbFetch_KazamResult)

# The store always returns 64-bit integers as `integer64`,
# convert them as requested by the `bigint` argument to `dbConnect()`
kazam_convert_bigint <- function(df, bigint) {
  if (bigint == "integer64") {
    return(df)
  }
  convert <- switch(bigint,
    # The specification asks for silent overflow
    integer = function(x) suppressWarnings(as.integer(x)),
    numeric = as.numeric,
    character = as.character
  )
  is_bigint <- vapply(df, bit64::is.integer64, logical(1))
  df[is_bigint] <- lapply(df[is_bigint], convert)
  df
}
