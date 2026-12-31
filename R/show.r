#' Show the Type of an HDF5 Object
#'
#' @param path Object path in the currently used HDF5 file.
#' @return HDFQL_* object type name.
#'
#' @keywords internal
get_object_type <- function(path) {
  script <- sprintf('SHOW TYPE "%s"', path)
  value <- execute_with_memory(script, integer(1L), "INTO")
  types <- hql_object_types()

  matches <- vapply(
    types,
    function(flag) bitwAnd(as.integer(value), as.integer(flag)) != 0L,
    logical(1L)
  )

  if (!any(matches)) {
    stop("Unknown HDFql object type.", call. = FALSE)
  }

  names(types)[matches]
}


#' Show an HDF5 Object's Data Type
#'
#' @param path Dataset or attribute path.
#' @param otype Optional qualifier: DATASET or ATTRIBUTE.
#' @return HDFQL_* data type name.
#'
#' @keywords internal
get_data_type <- function(path, otype = NULL) {
  qualifier <- if (is.null(otype)) {
    ""
  } else {
    paste0(" ", match.arg(otype, c("DATASET", "ATTRIBUTE")))
  }
  script <- sprintf('SHOW DATA TYPE%s "%s"', qualifier, path)
  value <- execute_with_memory(script, integer(1L), "INTO")
  type <- get_key(value, hql_data_types(), TRUE)
  if (is.null(type)) {
    stop("Unknown HDFql data type.", call. = FALSE)
  }
  type
}


#' Show an HDF5 Object's Dimensions
#'
#' @inheritParams get_data_type
#' @param max If TRUE, return maximum dimensions.
#' @return integer64 dimensions, empty for scalar objects.
#'
#' @keywords internal
get_dimension <- function(path, otype = NULL, max = FALSE) {
  stopifnot(is.logical(max), length(max) == 1L, !is.na(max))
  qualifier <- if (is.null(otype)) {
    ""
  } else {
    paste0(" ", match.arg(otype, c("DATASET", "ATTRIBUTE")))
  }
  script <- sprintf(
    'SHOW %sDIMENSION%s "%s"',
    if (max) "MAX " else "",
    qualifier,
    path
  )
  get_cursor_values(script)
}


#' Show an HDF5 Object's Character Set
#'
#' @inheritParams get_data_type
#' @return HDFQL_* character-set name.
#'
#' @keywords internal
get_charset <- function(path, otype = NULL) {
  qualifier <- if (is.null(otype)) {
    ""
  } else {
    paste0(" ", match.arg(otype, c("DATASET", "ATTRIBUTE")))
  }
  script <- sprintf('SHOW CHARSET%s "%s"', qualifier, path)
  value <- execute_with_memory(script, integer(1L), "INTO")
  mapping <- c(hql_charsets(), hql_constants("HDFQL_UNDEFINED"))
  type <- get_key(value[[1L]], mapping, TRUE)
  if (is.null(type)) {
    stop("Unknown HDFql character set.", call. = FALSE)
  }
  type
}


#' Show an HDF5 Object's Size in Bytes
#'
#' @inheritParams get_data_type
#' @return HDFQL_BIGINT byte count.
#'
#' @keywords internal
get_size <- function(path, otype = NULL) {
  qualifier <- if (is.null(otype)) {
    ""
  } else {
    paste0(" ", match.arg(otype, c("DATASET", "ATTRIBUTE")))
  }
  script <- sprintf('SHOW SIZE%s "%s"', qualifier, path)
  values <- get_cursor_values(script)
  if (length(values) != 1L) {
    stop("Expected one HDFql object size.", call. = FALSE)
  }
  values[[1L]]
}


#' Show the Size of an HDF5 File
#'
#' @param path Optional file path; NULL refers to the current file.
#' @return HDFQL_BIGINT byte count.
#'
#' @keywords internal
get_file_size <- function(path = NULL) {
  script <- if (is.null(path)) {
    "SHOW FILE SIZE"
  } else {
    sprintf('SHOW FILE SIZE "%s"', path)
  }
  values <- get_cursor_values(script)
  if (length(values) != 1L) {
    stop("Expected one HDFql file size.", call. = FALSE)
  }
  values[[1L]]
}


#' List HDF5 Objects
#'
#' @param path Optional group or dataset path. NULL lists the current group.
#' @param otype Optional filter: GROUP, DATASET, ATTRIBUTE, LINK,
#'   SOFT LINK, or EXTERNAL LINK.
#' @param where Optional HDFql WHERE expression. Not supported in HDFql
#'   2.6.0 due to a documented upstream defect.
#' @return Character vector of object names.
#'
#' @keywords internal
get_object_names <- function(path = NULL, otype = NULL, where = NULL) {
  if (!is.null(where)) {
    stop(
      "SHOW WHERE is unsupported in HDFql 2.6.0 due to a documented upstream issue.",
      call. = FALSE
    )
  }
  if (!is.null(path)) {
    stopifnot(
      is.character(path),
      length(path) == 1L,
      !is.na(path),
      nzchar(path)
    )
  }
  if (!is.null(otype)) {
    otype <- match.arg(
      otype,
      c(
        "GROUP",
        "DATASET",
        "ATTRIBUTE",
        "LINK",
        "SOFT LINK",
        "EXTERNAL LINK"
      )
    )
  }
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  script <- if (is.null(path)) {
    paste0("SHOW", qualifier)
  } else {
    sprintf('SHOW%s "%s"', qualifier, paste0(sub('/$', '', path), '/'))
  }
  get_cursor_values(script)
}


#' Show Members of an HDF5 Object
#'
#' @param path Path of an enumeration or compound dataset or attribute.
#' @param otype Optional qualifier: DATASET or ATTRIBUTE.
#' @return A list of flattened member metadata values in HDFql cursor order.
#'
#' @keywords internal
get_object_members <- function(path, otype = NULL) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  dtype <- get_data_type(path, otype)
  if (!dtype %in% c("HDFQL_ENUMERATION", "HDFQL_COMPOUND")) {
    stop(
      "Object is not an HDFql enumeration or compound.",
      call. = FALSE
    )
  }
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  script <- sprintf('SHOW MEMBER%s "%s"', qualifier, path)
  get_cursor_values(script)
}
