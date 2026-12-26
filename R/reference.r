#' Resolve HDFql Constants
#'
#' Retrieve explicitly named constants from the loaded HDFql wrapper.
#'
#' @param names Character vector of constant names.
#' @return Named list of scalar constant values.
#' @keywords internal
hql_constants <- function(names) {
  hql <- hql_connection("wrapper")
  if (!is.character(names) || anyNA(names) || anyDuplicated(names)) {
    stop(
      "`names` must be unique, nonmissing character values.",
      call. = FALSE
    )
  }
  missing <- names[
    !vapply(names, exists, logical(1), envir = hql, inherits = FALSE)
  ]
  if (length(missing)) {
    stop(
      "Missing HDFql constants: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  stats::setNames(
    lapply(names, get, envir = hql, inherits = FALSE),
    names
  )
}


#' Look Up an HDFql Reference
#'
#' @param x Name or scalar value to look up.
#' @param l Named list of scalar values.
#' @param invert If `TRUE`, look up a name by its value.
#' @return Matching value or name; `NULL` if absent. Reverse lookup raises
#'   an error when several names share the same value.
#' @keywords internal
get_key <- function(x, l, invert = FALSE) {
  if (!length(l)) {
    stop("Cannot look up an empty reference mapping.", call. = FALSE)
  }
  if (length(x) != 1L || is.na(x)) {
    stop("Lookup requires one nonmissing value.", call. = FALSE)
  }
  if (!isTRUE(invert)) {
    return(l[[as.character(x)]])
  }
  matches <- which(vapply(
    l,
    function(value) {
      length(value) == 1L && isTRUE(value == x)
    },
    logical(1)
  ))
  if (!length(matches)) {
    return(NULL)
  }
  if (length(matches) > 1L) {
    stop(
      "Ambiguous HDFql reference value: ",
      as.character(x),
      call. = FALSE
    )
  }
  names(l)[matches]
}


#' HDFql Object Types
#' @return Named list of HDFql object-type constants.
#' @keywords internal
hql_object_types <- function() {
  hql_constants(paste0(
    "HDFQL_",
    c(
      "GROUP",
      "DATASET",
      "ATTRIBUTE",
      "SOFT_LINK",
      "EXTERNAL_LINK"
    )
  ))
}


#' HDFql Data Types
#' @return Named list of HDFql data-type constants.
#' @keywords internal
hql_data_types <- function() {
  hql_constants(paste0(
    "HDFQL_",
    c(
      "TINYINT",
      "UNSIGNED_TINYINT",
      "SMALLINT",
      "UNSIGNED_SMALLINT",
      "INT",
      "UNSIGNED_INT",
      "BIGINT",
      "UNSIGNED_BIGINT",
      "FLOAT",
      "DOUBLE",
      "CHAR",
      "VARTINYINT",
      "UNSIGNED_VARTINYINT",
      "VARSMALLINT",
      "UNSIGNED_VARSMALLINT",
      "VARINT",
      "UNSIGNED_VARINT",
      "VARBIGINT",
      "UNSIGNED_VARBIGINT",
      "VARFLOAT",
      "VARDOUBLE",
      "VARCHAR",
      "OPAQUE",
      "BITFIELD",
      "ENUMERATION",
      "COMPOUND",
      "REFERENCE",
      "UNDEFINED"
    )
  ))
}


#' HDFql Character Sets
#' @return Named list of HDFql character-set constants.
#' @keywords internal
hql_charsets <- function() {
  hql_constants(c("HDFQL_ASCII", "HDFQL_UTF8"))
}


#' HDFql Error Codes
#' @return Named list of HDFql status/error constants.
#' @keywords internal
hql_error_types <- function() {
  hql <- hql_connection("wrapper")
  names <- grep(
    "^HDFQL_ERROR_",
    ls(hql, all.names = TRUE),
    value = TRUE
  )
  hql_constants(c("HDFQL_SUCCESS", names))
}


#' HDFql to R Storage Types
#'
#' This mapping describes potential R representations, not lossless
#' conversions. Narrow/unsigned and 64-bit types require validation during
#' actual data transfer.
#' @return Named list mapping HDFql type names to R storage types.
#' @keywords internal
hql_Rtypes <- function() {
  as.list(c(
    HDFQL_TINYINT = "integer",
    HDFQL_UNSIGNED_TINYINT = "integer",
    HDFQL_SMALLINT = "integer",
    HDFQL_UNSIGNED_SMALLINT = "integer",
    HDFQL_INT = "integer",
    HDFQL_UNSIGNED_INT = "double",
    HDFQL_BIGINT = "integer64",
    HDFQL_UNSIGNED_BIGINT = "integer64",
    HDFQL_FLOAT = "double",
    HDFQL_DOUBLE = "double",
    HDFQL_CHAR = "character",
    HDFQL_VARCHAR = "character"
  ))
}


#' HDFql Cursor Readers
#'
#' Return typed cursor getter functions from the native R wrapper. These
#' are called only after the default cursor has been positioned.
#' @return Named list of callable cursor getters.
#' @keywords internal
hql_data_cursors <- function() {
  hql <- hql_connection("wrapper")
  types <- c(
    TINYINT = "tinyint",
    UNSIGNED_TINYINT = "unsigned_tinyint",
    SMALLINT = "smallint",
    UNSIGNED_SMALLINT = "unsigned_smallint",
    INT = "int",
    UNSIGNED_INT = "unsigned_int",
    BIGINT = "bigint",
    UNSIGNED_BIGINT = "unsigned_bigint",
    FLOAT = "float",
    DOUBLE = "double",
    CHAR = "char",
    VARCHAR = "char"
  )
  symbols <- paste0("hdfql_cursor_get_", unname(types))
  missing <- symbols[
    !vapply(symbols, exists, logical(1), envir = hql, inherits = FALSE)
  ]
  if (length(missing)) {
    stop(
      "Missing HDFql cursor functions: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  stats::setNames(
    lapply(symbols, get, envir = hql, inherits = FALSE),
    paste0("HDFQL_", names(types))
  )
}
