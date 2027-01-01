#' Define an HDFql Hyperslab Selection
#'
#' Coordinates are zero-based, following HDFql. Each dimension is
#' specified by start, stride, count, and block. Scalar stride and block
#' values apply to every dimension.
#'
#' @param start Nonnegative whole-number starting coordinate per dimension.
#' @param stride Positive whole-number distance between block starts;
#'   scalar values are recycled across dimensions.
#' @param count Positive whole-number number of blocks per dimension.
#' @param block Positive whole-number size of each block; scalar values
#'   are recycled across dimensions.
#' @return An internal `hql_slab` selection specification.
#'
#' @keywords internal
slab <- function(start, stride = 1L, count, block = 1L) {
  valid <- function(x, positive = TRUE) {
    is.numeric(x) &&
      length(x) > 0L &&
      !anyNA(x) &&
      all(is.finite(x)) &&
      all(x == floor(x)) &&
      all(x >= if (positive) 1 else 0) &&
      all(x <= 2^53)
  }
  if (!valid(start, FALSE) || !valid(count)) {
    stop(
      "`start` must be nonnegative and `count` positive whole numbers.",
      call. = FALSE
    )
  }
  rank <- length(start)
  if (length(count) != rank) {
    stop("`count` must have one value per dimension.", call. = FALSE)
  }
  if (!valid(stride) || !length(stride) %in% c(1L, rank)) {
    stop(
      "`stride` must be positive whole numbers, scalar or per dimension.",
      call. = FALSE
    )
  }
  if (!valid(block) || !length(block) %in% c(1L, rank)) {
    stop(
      "`block` must be positive whole numbers, scalar or per dimension.",
      call. = FALSE
    )
  }
  structure(
    list(
      start = start,
      stride = rep(stride, length.out = rank),
      count = count,
      block = rep(block, length.out = rank)
    ),
    class = "hql_slab"
  )
}


#' Format an HDFql Hyperslab Selection
#' @param x A selection created by `slab()`.
#' @return Bracketed HDFql selection expression.
#'
#' @keywords internal
format_slab <- function(x) {
  stopifnot(inherits(x, "hql_slab"))
  parts <- vapply(
    seq_along(x$start),
    function(i) {
      paste(
        vapply(
          x[c("start", "stride", "count", "block")],
          function(v) sprintf("%.0f", v[i]),
          character(1L)
        ),
        collapse = ":"
      )
    },
    character(1L)
  )
  paste0("[", paste(parts, collapse = ", "), "]")
}


#' Define an HDFql Point Selection
#'
#' @param coordinates Matrix of zero-based point coordinates, one row per point.
#' @return Not yet implemented.
#'
#' @keywords internal
point <- function(coordinates) {
  stop("Point selections are not supported yet.", call. = FALSE)
}


#' Define an HDFql Chunk Selection
#'
#' @param numbers Chunk numbers in HDFql's native indexing convention.
#' @return Not yet implemented.
#'
#' @keywords internal
chunk <- function(numbers) {
  stop("Chunk selections are not supported yet.", call. = FALSE)
}
