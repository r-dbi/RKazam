#' @include RKazam-package.R
NULL

#' DBI methods
#'
#' Implementations of pure virtual functions defined in the `DBI` package.
#' @name DBI
NULL

#' Kazam driver
#'
#' TBD.
#'
#' @export
#' @examples
#' \dontrun{
#' #' library(DBI)
#' RKazam::Kazam()
#' }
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
