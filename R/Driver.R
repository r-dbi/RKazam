#' @include RKazam-package.R
NULL

#' DBI methods
#'
#' Implementations of pure virtual functions defined in the `DBI` package.
#' @name DBI
NULL

#' Kazam driver
#'
#' Creates a driver object for use with [DBI::dbConnect()].
#' The data is stored in a DuckDB database, see the `dbname` argument
#' of the [dbConnect()][DBI] method.
#'
#' @export
#' @examples
#' library(DBI)
#' con <- dbConnect(RKazam::Kazam())
#' dbWriteTable(con, "mtcars", mtcars)
#' dbGetQuery(con, "SELECT * FROM mtcars WHERE cyl = 4")
#' dbDisconnect(con)
Kazam <- function() {
  new("KazamDriver")
}

#' @rdname DBI
#' @export
setClass(
  "KazamDriver",
  contains = "DBIDriver",
  # The driver holds no state, it only serves for method dispatch.
  slots = list()
)

#' @export
DBI::dbCanConnect

#' @export
DBI::Id
