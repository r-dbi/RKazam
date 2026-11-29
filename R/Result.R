#' @include Connection.R
NULL

KazamResult <- function(connection, statement) {
  # TODO: Initialize result
  new("KazamResult",
    connection = connection,
    statement = statement
  )
}

#' @rdname DBI
#' @export
setClass(
  "KazamResult",
  contains = "DBIResult",
  slots = list(
    connection = "KazamConnection",
    statement = "character",
    # TODO: Keep the state of the result set in this environment,
    # so that all copies of a result see that it has been cleared
    state = "environment"
  )
)
