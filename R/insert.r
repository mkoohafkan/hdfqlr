#' Write Data to an HDF5 Dataset or Attribute
#'
#' @param x R vector or array of values to write.
#' @param path Object path in the current HDF5 file.
#' @param otype Optional DATASET or ATTRIBUTE qualifier.
#' @param transpose Reorder R arrays to native HDFql memory order.
#' @param parallel Request parallel insertion (requires MPI-enabled HDFql).
#' @return Invisibly NULL on success.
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
  if (identical(dtype, "HDFQL_VARCHAR")) {
    stop(
      "VARCHAR memory writes are unsupported in HDFql 2.6.0.",
      call. = FALSE
    )
  }

  shape <- as.numeric(get_dimension(path, otype))
  if (
    any(!is.finite(shape)) ||
      any(shape < 0) ||
      any(shape != floor(shape)) ||
      prod(shape) > .Machine$integer.max
  ) {
    stop("Unsupported HDFql object dimensions.", call. = FALSE)
  }
  count <- if (length(shape)) prod(shape) else 1L

  if (identical(dtype, "HDFQL_CHAR")) {
    if (!is.character(x) || anyNA(x) || length(x) != count) {
      stop(
        "CHAR input must contain one nonmissing string per HDFql element.",
        call. = FALSE
      )
    }
    if (
      length(shape) > 1L &&
        !is.null(dim(x)) &&
        transpose &&
        !identical(as.numeric(dim(x)), shape)
    ) {
      stop(
        "Input array dimensions do not match the HDFql object.",
        call. = FALSE
      )
    }

    size <- get_size(path, otype)
    if (
      length(size) != 1L ||
        is.na(size) ||
        size < bit64::as.integer64(0) ||
        size > bit64::as.integer64(.Machine$integer.max)
    ) {
      stop("Unsupported CHAR buffer size.", call. = FALSE)
    }
    total <- as.integer(size)
    if (count == 0L) {
      if (total != 0L) {
        stop("CHAR size and dimensions disagree.", call. = FALSE)
      }
      stop("Empty CHAR memory writes are not supported.", call. = FALSE)
    }
    if (total == 0L || total %% count != 0L) {
      stop(
        "CHAR size is not divisible by the number of elements.",
        call. = FALSE
      )
    }
    width <- as.integer(total / count)
    if (length(shape) > 1L && !is.null(dim(x)) && transpose) {
      x <- aperm(x)
    }
    strings <- as.vector(x)
    parts <- lapply(strings, function(value) {
      bytes <- as.integer(charToRaw(value))
      if (length(bytes) > width) {
        stop(
          "String byte length exceeds the fixed CHAR width.",
          call. = FALSE
        )
      }
      c(bytes, integer(width - length(bytes)))
    })
    buffer <- as.integer(unlist(parts, use.names = FALSE))
    if (length(buffer) != total) {
      stop("Constructed CHAR buffer has incorrect size.", call. = FALSE)
    }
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
    if (length(x) != count) {
      stop(
        "Input length does not match the HDFql object dimensions.",
        call. = FALSE
      )
    }
    if (length(shape) > 1L && !is.null(dim(x)) && transpose) {
      if (!identical(as.numeric(dim(x)), shape)) {
        stop(
          "Input array dimensions do not match the HDFql object.",
          call. = FALSE
        )
      }
      buffer <- aperm(x)
    } else {
      buffer <- x
    }
  }

  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'INSERT INTO %s"%s"%s VALUES',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else ""
  )
  execute_with_memory(script, buffer, "FROM")
}
