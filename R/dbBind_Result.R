#' @rdname DBI
#' @inheritParams DBI::dbBind
#' @usage NULL
dbBind_KazamResult <- function(res, params, ...) {
  inner <- kazam_inner(res)

  params <- kazam_bind_params(params)

  # The store matches the values to the placeholders,
  # and fails if their number or names don't match.
  DBI::dbBind(inner, params)

  # A new set of parameters starts a new result
  res@state$rows_fetched <- 0L
  invisible(res)
}
#' @rdname DBI
#' @export
setMethod("dbBind", "KazamResult", dbBind_KazamResult)

# Validates parameters and converts R types that the store doesn't understand.
# Shared by the methods for KazamResult and KazamResultArrow.
kazam_bind_params <- function(params) {
  # An atomic vector binds one value per placeholder
  if (is.atomic(params)) {
    params <- as.list(params)
  }
  if (!is.list(params)) {
    stop("`params` must be a list.", call. = FALSE)
  }
  lengths <- vapply(params, NROW, integer(1))
  if (length(unique(lengths)) > 1L) {
    stop("All elements of `params` must have the same length.", call. = FALSE)
  }

  params <- lapply(params, kazam_bind_value)

  params
}

kazam_bind_value <- function(x) {
  # Factors are stored as strings, see kazam_data_type()
  if (is.factor(x)) {
    warning("Factors are bound as character values.", call. = FALSE)
    return(as.character(x))
  }
  x
}
