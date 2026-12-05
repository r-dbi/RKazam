#' @rdname DBI
#' @inheritParams methods::show
#' @usage NULL
show_KazamResultArrow <- function(object) {
  cat("<KazamResultArrow>\n")
  # TODO: Print more details
}
#' @rdname DBI
#' @export
setMethod("show", "KazamResultArrow", show_KazamResultArrow)
