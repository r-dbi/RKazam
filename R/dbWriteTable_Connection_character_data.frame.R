#' @rdname DBI
#' @inheritParams DBI::dbWriteTable
#' @param overwrite Allow overwriting the destination table. Cannot be
#'   `TRUE` if `append` is also `TRUE`.
#' @param append Allow appending to the destination table. Cannot be
#'   `TRUE` if `overwrite` is also `TRUE`.
#' @param field.types character vector of named  SQL field types where
#'   the names are the names of new table's columns. If missing, types inferred
#'   with [DBI::dbDataType()]).
#' @param row.names A logical specifying whether the `row.names` should be
#'   output to the output DBMS table; if `TRUE`, an extra field whose name
#'   will be whatever the R identifier `"row.names"` maps to the DBMS (see
#'   [DBI::make.db.names()]). If `NA` will add rows names if
#'   they are characters, otherwise will ignore.
#' @param temporary a logical specifying whether the new table should be
#'   temporary. Its default is `FALSE`.
#' @usage NULL
dbWriteTable_KazamConnection_character_data.frame <- function(conn, name, value, overwrite = FALSE, append = FALSE, ...,
                                                              field.types = NULL, row.names = NULL, temporary = FALSE) {
  # Creates the table with dbCreateTable() and inserts the rows with dbAppendTable(),
  # which binds them as parameters.
  # A back end with a bulk loading API would use that instead.
  if (is.null(row.names)) row.names <- FALSE
  if ((!is.logical(row.names) && !is.character(row.names)) || length(row.names) != 1L) {
    stop("`row.names` must be a logical scalar or a string")
  }
  if (!is.logical(overwrite) || length(overwrite) != 1L || is.na(overwrite)) {
    stop("`overwrite` must be a logical scalar")
  }
  if (!is.logical(append) || length(append) != 1L || is.na(append)) {
    stop("`append` must be a logical scalar")
  }
  if (!is.logical(temporary) || length(temporary) != 1L) {
    stop("`temporary` must be a logical scalar")
  }
  if (overwrite && append) {
    stop("overwrite and append cannot both be TRUE")
  }
  if (!is.null(field.types) && !(is.character(field.types) && !is.null(names(field.types)) && !anyDuplicated(names(field.types)))) {
    stop("`field.types` must be a named character vector with unique names, or NULL")
  }
  if (append && !is.null(field.types)) {
    stop("Cannot specify `field.types` with `append = TRUE`")
  }

  write <- function() {
    if (overwrite) {
      # Only a missing table is fine, any other error is passed on
      dbRemoveTable(conn, name, temporary = temporary, fail_if_missing = FALSE)
    }

    value <- sqlRownamesToColumn(value, row.names)
    # Factors are written as strings without the warning that dbBind() gives
    is_factor <- vapply(value, is.factor, logical(1))
    value[is_factor] <- lapply(value[is_factor], as.character)

    # Appending to a table that doesn't exist creates it
    if (!append || overwrite || !dbExistsTable(conn, name)) {
      if (is.null(field.types)) {
        combined_field_types <- lapply(value, dbDataType, dbObj = conn)
      } else {
        combined_field_types <- rep("", length(value))
        names(combined_field_types) <- names(value)
        field_types_idx <- match(names(field.types), names(combined_field_types))
        stopifnot(!any(is.na(field_types_idx)))
        combined_field_types[field_types_idx] <- field.types
        values_idx <- setdiff(seq_along(value), field_types_idx)
        combined_field_types[values_idx] <- lapply(value[values_idx], dbDataType, dbObj = conn)
      }

      dbCreateTable(
        conn = conn,
        name = name,
        fields = combined_field_types,
        temporary = temporary
      )
    }

    if (nrow(value) > 0) {
      dbAppendTable(conn, name, value)
    }
  }

  # Dropping, creating, and filling the table happen together or not at all.
  # Inside a transaction of the caller, the caller decides.
  if (conn@state$in_transaction) {
    write()
  } else {
    # Not dbWithTransaction(), which rolls back only on errors:
    # on.exit() also rolls back when a handler for a warning ends the call early.
    # The handler is registered before the transaction begins,
    # so that an interrupt in between can't leave it open.
    # It acts only on a transaction that is still open.
    committed <- FALSE
    on.exit(
      if (!committed && dbIsValid(conn) && conn@state$in_transaction) {
        # A failing rollback must not mask the error that caused it
        tryCatch(dbRollback(conn), error = function(e) NULL)
      },
      add = TRUE
    )
    dbBegin(conn)
    write()
    dbCommit(conn)
    committed <- TRUE
  }

  invisible(TRUE)
}
#' @rdname DBI
#' @export
setMethod("dbWriteTable", c("KazamConnection", "character", "data.frame"), dbWriteTable_KazamConnection_character_data.frame)
