#' Read Data from an HDF5 Dataset or Attribute
#'
#' @param path Object path in the currently used HDF5 file.
#' @param otype Optional object qualifier, DATASET or ATTRIBUTE.
#' @param transpose Reorder native HDFql array order to R array order.
#' @param parallel Request parallel selection (requires MPI-enabled HDFql).
#' @param selection Optional selection from `slab()`; NULL selects all elements.
#' @return An R vector or array.
#'
#' @keywords internal
get_data <- function(
  path,
  otype = NULL,
  transpose = TRUE,
  parallel = FALSE,
  selection = NULL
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
  if (!is.null(selection) && identical(dtype, "HDFQL_CHAR")) {
    stop("Partial CHAR transfers are not supported yet.", call. = FALSE)
  }
  if (identical(dtype, "HDFQL_CHAR")) {
    return(get_char_data(path, otype, transpose, parallel))
  }
  if (identical(dtype, "HDFQL_VARCHAR")) {
    stop(
      "VARCHAR memory retrieval is unsupported in HDFql 2.6.0.",
      call. = FALSE
    )
  }
  rtype <- dtype_to_rtype(dtype)
  shape <- as.numeric(get_dimension(path, otype))
  if (
    any(!is.finite(shape)) ||
      any(shape < 0) ||
      prod(shape) > .Machine$integer.max
  ) {
    stop("Unsupported HDFql object dimensions.", call. = FALSE)
  }
  if (!is.null(selection)) {
    if (length(shape) != length(selection$start)) {
      stop("Selection rank does not match object rank.", call. = FALSE)
    }
    last <- selection$start +
      (selection$count - 1) * selection$stride +
      selection$block
    if (any(last > shape)) {
      stop("Selection exceeds object dimensions.", call. = FALSE)
    }
    if (any(selection$count > 1 & selection$stride < selection$block)) {
      stop("Overlapping slab blocks are not supported.", call. = FALSE)
    }
    if (identical(dtype, "HDFQL_CHAR")) {
      stop(
        "Partial CHAR transfers are not supported yet.",
        call. = FALSE
      )
    }
    shape <- selection$count * selection$block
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
    'SELECT FROM %s"%s"%s%s',
    qualifier,
    path,
    if (is.null(selection)) "" else format_slab(selection),
    if (parallel) " IN PARALLEL" else ""
  )
  out <- execute_with_memory(script, values, "INTO")
  if (length(shape) > 1L && transpose) {
    out <- aperm(out)
  }
  out
}

#' Read Fixed-width CHAR Values Through Registered Memory
#'
#' @inheritParams get_data
#' @return Character vector or array.
#'
#' @keywords internal
get_char_data <- function(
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

  shape <- as.numeric(get_dimension(path, otype))
  if (
    any(!is.finite(shape)) ||
      any(shape < 0) ||
      any(shape != floor(shape)) ||
      prod(shape) > .Machine$integer.max
  ) {
    stop("Unsupported HDFql CHAR dimensions.", call. = FALSE)
  }
  count <- if (length(shape)) prod(shape) else 1L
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
    values <- character()
    if (length(shape) > 1L) {
      dim(values) <- rev(as.integer(shape))
    }
    if (length(shape) > 1L && transpose) {
      values <- aperm(values)
    }
    return(values)
  }
  if (total == 0L || total %% count != 0L) {
    stop(
      "CHAR size is not divisible by the number of elements.",
      call. = FALSE
    )
  }
  width <- total / count
  bytes <- integer(total)
  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf(
    'SELECT FROM %s"%s"%s',
    qualifier,
    path,
    if (parallel) " IN PARALLEL" else ""
  )
  bytes <- execute_with_memory(script, bytes, "INTO")
  if (
    length(bytes) != total ||
      anyNA(bytes) ||
      any(bytes < 0L | bytes > 255L)
  ) {
    stop("Invalid CHAR bytes returned by HDFql.", call. = FALSE)
  }
  values <- vapply(
    seq_len(count),
    function(i) {
      start <- (i - 1L) * width + 1L
      chunk <- bytes[seq.int(start, length.out = width)]
      while (length(chunk) && tail(chunk, 1L) == 0L) {
        chunk <- head(chunk, -1L)
      }
      if (!length(chunk)) "" else rawToChar(as.raw(chunk))
    },
    character(1)
  )
  if (length(shape) > 1L) {
    dim(values) <- rev(as.integer(shape))
  }
  if (length(shape) > 1L && transpose) {
    values <- aperm(values)
  }
  values
}
