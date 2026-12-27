#' Write Data to an HDF5 Dataset or Attribute
#'
#' @param x R vector or array containing the values to write.
#' @param path Object path in the current HDF5 file.
#' @param otype Optional qualifier: DATASET or ATTRIBUTE.
#' @param transpose Reorder R arrays to native HDFql memory order.
#' @param parallel Request parallel insertion (requires MPI-enabled HDFql).
#' @return Invisibly NULL on success.
#'
#' @keywords internal
set_data <- function(
  x,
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
    return(set_char_data(x, path, otype, parallel = parallel))
  }
  expected <- dtype_to_rtype(dtype)
  actual <- if (inherits(x, "integer64")) "integer64" else typeof(x)
  if (!identical(actual, expected)) {
    stop(
      "Input data type '",
      actual,
      "' does not match ",
      dtype,
      " (expected '",
      expected,
      "').",
      call. = FALSE
    )
  }
  dims <- as.numeric(get_dimension(path, otype))
  n <- if (length(dims)) prod(dims) else 1
  if (length(x) != n) {
    stop(
      "Input length does not match the HDFql object dimensions.",
      call. = FALSE
    )
  }
  if (length(dims) > 1L && !is.null(dim(x)) && transpose) {
    if (!identical(as.numeric(dim(x)), dims)) {
      stop(
        "Input array dimensions do not match the HDFql object.",
        call. = FALSE
      )
    }
    x <- aperm(x)
  }
  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'INSERT INTO %s"%s"%s VALUES',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else ""
  )
  execute_with_memory(script, x, "FROM")
}


#' Write Character Data to an HDF5 Object
#'
#' @inheritParams set_data
#' @return Invisibly NULL on success.
#'
#' @keywords internal
set_char_data <- function(x, path, otype = NULL, parallel = FALSE) {
  if (!is.character(x) || anyNA(x) || !length(x)) {
    stop(
      "`x` must be a nonempty character vector without missing values.",
      call. = FALSE
    )
  }
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  stopifnot(
    is.logical(parallel),
    length(parallel) == 1L,
    !is.na(parallel)
  )
  dims <- as.numeric(get_dimension(path, otype))
  expected <- if (length(dims)) prod(dims) else 1
  if (length(x) != expected) {
    stop(
      "Input length does not match the HDFql object dimensions.",
      call. = FALSE
    )
  }
  # VALUES accepts a comma-separated sequence of quoted strings. Escape
  # embedded double quotes by doubling them rather than rejecting input.
  quoted <- paste0(
    '"',
    gsub('"', '""', as.vector(x), fixed = TRUE),
    '"'
  )
  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'INSERT INTO %s"%s"%s VALUES(%s)',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else "",
    paste(quoted, collapse = ", ")
  )
  execute_hql(script)
}
