# Read HDF5 datasets and attributes using HDFql SELECT.

#' Read Data from an HDF5 Dataset or Attribute
#'
#' @param path Object path in the currently used HDF5 file.
#' @param otype Optional object qualifier, DATASET or ATTRIBUTE.
#' @param transpose Reorder array dimensions from native HDFql memory order
#'   to the order reported by SHOW DIMENSION.
#' @param parallel Request HDFql parallel selection. Requires a file opened
#'   in parallel and an MPI-enabled HDFql installation.
#' @return An R vector or array.
#'
#' @keywords internal
get_data <- function(
  path,
  otype = NULL,
  transpose = TRUE,
  parallel = FALSE
) {
  stopifnot(
    is.logical(transpose),
    length(transpose) == 1L,
    !is.na(transpose)
  )
  stopifnot(
    is.logical(parallel),
    length(parallel) == 1L,
    !is.na(parallel)
  )
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  dtype <- get_data_type(path, otype)
  if (dtype %in% c("HDFQL_CHAR", "HDFQL_VARCHAR")) {
    return(get_char_data(path, otype, parallel = parallel))
  }
  rtype <- dtype_to_rtype(dtype)
  dims <- get_dimension(path, otype)
  shape <- as.numeric(dims)
  if (
    any(!is.finite(shape)) ||
      any(shape < 0) ||
      prod(shape) > .Machine$integer.max
  ) {
    stop("Unsupported HDFql object dimensions.", call. = FALSE)
  }
  n <- if (length(shape)) prod(shape) else 1L
  if (rtype == "integer64") {
    values <- bit64::as.integer64(rep(0, n))
  } else {
    values <- vector(rtype, n)
  }
  if (length(shape) > 1L) {
    dim(values) <- rev(as.integer(shape))
  }

  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'SELECT FROM %s"%s"%s',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else ""
  )
  out <- execute_with_memory(script, values, "INTO")
  if (length(shape) > 1L && transpose) {
    out <- aperm(out)
  }
  out
}


#' Read Character Data from an HDF5 Dataset or Attribute
#'
#' @inheritParams get_data
#' @return Character vector of values read through the HDFql cursor.
#'
#' @keywords internal
get_char_data <- function(path, otype = NULL, parallel = FALSE) {
  stopifnot(
    is.logical(parallel),
    length(parallel) == 1L,
    !is.na(parallel)
  )
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'SELECT FROM %s"%s"%s',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else ""
  )
  get_cursor_values(script)
}
