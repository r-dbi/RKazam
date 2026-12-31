#' @include RKazam-package.R
NULL

# Glue between the DBI methods and the database client.
#
# The DBI methods in R/db*_*.R validate their arguments and call the
# glue_*() functions defined here.
# The glue owns the state of DBI objects and converts between the conventions
# of R and DBI and those of the client in R/kazam-client.R.
# The DBI methods never call the client or the server directly.

# Driver ----------------------------------------------------------------------

# A driver object holds no resources: there is nothing to open or to close
# before connecting, so a driver is always valid.
# A back end that loads a shared library or starts a service would check here
# that it is still available.
glue_driver_is_valid <- function(drv) {
  TRUE
}
