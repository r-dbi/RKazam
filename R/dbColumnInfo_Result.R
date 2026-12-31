#' @rdname DBI
#' @inheritParams DBI::dbColumnInfo
#' @usage NULL
dbColumnInfo_KazamResult <- function(res, ...) {
  glue_column_info(res)
}
#' @rdname DBI
#' @export
setMethod("dbColumnInfo", "KazamResult", dbColumnInfo_KazamResult)
