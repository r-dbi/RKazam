#' @rdname DBI
#' @inheritParams DBI::dbColumnInfo
#' @usage NULL
dbColumnInfo_KazamResult <- function(res, ...) {
  # Names and R types of the columns, as reported by the store
  DBI::dbColumnInfo(kazam_inner(res))
}
#' @rdname DBI
#' @export
setMethod("dbColumnInfo", "KazamResult", dbColumnInfo_KazamResult)
