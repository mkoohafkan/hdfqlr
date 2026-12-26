#' Show the Type of an HDF5 Object
#'
#' @param path Object path in the currently used HDF5 file.
#' @return An HDFQL_* object type name.
#'
#' @keywords internal
get_object_type <- function(path) {
  script <- sprintf('SHOW TYPE "%s"', path)
  value <- execute_with_memory(script, integer(1L), "INTO")
  type <- get_key(value[[1L]], hql_object_types(), TRUE)
  if (is.null(type)) {
    stop("Unknown HDFql object type.", call. = FALSE)
  }
  type
}


#' Show an HDF5 Object's Data Type
#'
#' @param path Dataset or attribute path.
#' @param otype Optional object qualifier: DATASET or ATTRIBUTE.
#' @return An HDFQL_* data type name.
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
  type <- get_key(value[[1L]], hql_data_types(), TRUE)
  if (is.null(type)) {
    stop("Unknown HDFql data type.", call. = FALSE)
  }
  type
}


#' Show an HDF5 Object's Dimensions
#'
#' @inheritParams get_data_type
#' @param max If TRUE, return maximum rather than current dimensions.
#' @return A vector of HDFQL_BIGINT dimensions; empty for scalar objects.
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
#' @return An HDFQL_* character set name, including HDFQL_UNDEFINED.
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
#' @param path Optional file path; NULL refers to the currently used file.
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

#' Show Attribute Names of an HDF5 Object
#'
#' @param path Group or dataset path; NULL refers to the current group.
#' @return Character vector of attribute names.
#'
#' @keywords internal
get_attr_names <- function(path = NULL) {
  if (is.null(path)) {
    script <- "SHOW ATTRIBUTE"
  } else {
    script <- sprintf(
      'SHOW ATTRIBUTE "%s"',
      paste0(sub('/$', '', path), '/')
    )
  }
  get_cursor_values(script)
}
