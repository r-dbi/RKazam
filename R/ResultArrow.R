#' @include Connection.R
NULL

KazamResultArrow <- function(connection, statement) {
  # TODO: Initialize result
  new("KazamResultArrow",
    connection = connection,
    statement = statement
  )
}

#' @rdname DBI
#' @export
setClass(
  "KazamResultArrow",
  contains = "DBIResultArrow",
  slots = list(
    connection = "KazamConnection",
    statement = "character",
    # TODO: Keep the state of the result set in this environment,
    # so that all copies of a result see that it has been cleared
    state = "environment"
  )
)
