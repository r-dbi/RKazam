#' @rdname DBI
#' @inheritParams DBI::dbFetch
#' @usage NULL
dbFetch_KazamResult <- function(res, n = -1, ...) {
  # DBI allows NA, which leaves the number of rows to the back end:
  # Kazam then returns all remaining rows.
  if (is.atomic(n) && length(n) == 1 && is.na(n)) {
    n <- -1
  }
  # Otherwise, a whole number of rows, or -1 or Inf for all rows.
  if (
    !is.numeric(n) ||
      length(n) != 1 ||
      n < -1 ||
      (is.finite(n) && n != trunc(n))
  ) {
    stop("`n` must be a whole number, -1, Inf, or NA.", call. = FALSE)
  }
  glue_fetch(res, n)
}
#' @rdname DBI
#' @export
setMethod("dbFetch", "KazamResult", dbFetch_KazamResult)
