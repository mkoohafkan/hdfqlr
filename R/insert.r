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

  # HDFql 2.6.0 documents broken variable-length memory redirection.
  # Reject before calling the native wrapper, which can terminate R.
  if (identical(dtype, "HDFQL_VARCHAR")) {
    stop(
      "VARCHAR memory writes are unsupported in HDFql 2.6.0.",
      call. = FALSE
    )
  }

  if (identical(dtype, "HDFQL_CHAR")) {
    if (!is.character(x) || length(x) != 1L || anyNA(x)) {
      stop(
        "CHAR memory writes require one nonmissing R string.",
        call. = FALSE
      )
    }

    # The R wrapper's working CHAR memory representation is an integer
    # vector containing the bytes of the string, not an R character vector.
    bytes <- as.integer(charToRaw(x))
    expected_size <- as.numeric(get_size(path, otype))
    if (
      length(expected_size) != 1L ||
        is.na(expected_size) ||
        !is.finite(expected_size) ||
        expected_size < 0 ||
        expected_size != floor(expected_size)
    ) {
      stop("Invalid HDFql object size.", call. = FALSE)
    }
    if (length(bytes) != expected_size) {
      stop(
        "String byte length does not match the HDFql object size ",
        "(expected ",
        expected_size,
        ", got ",
        length(bytes),
        ").",
        call. = FALSE
      )
    }
    x <- bytes
  } else {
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
