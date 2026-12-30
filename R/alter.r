#' Alter the Dimensions of an HDF5 Dataset
#'
#' @param path Path of the dataset within the HDF5 file.
#' @param dims Numeric vector of whole-number dimension sizes (absolute mode)
#'   or offsets (relative mode). NA leaves a dimension unchanged.
#' @param relative If TRUE, interpret every nonmissing value as a signed
#'   offset. Otherwise, interpret values as absolute extents.
#' @param file Optional HDF5 filename. NULL uses the current file.
#' @return Invisibly, `path`.
#'
#' @keywords internal
alter_dimension <- function(path, dims, relative = FALSE, file = NULL) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.logical(relative),
    length(relative) == 1L,
    !is.na(relative)
  )
  if (!is.null(file)) {
    stopifnot(
      is.character(file),
      length(file) == 1L,
      !is.na(file),
      nzchar(file)
    )
  }
  if (
    !is.numeric(dims) ||
      !length(dims) ||
      any(!is.na(dims) & !is.finite(dims)) ||
      any(!is.na(dims) & dims != floor(dims))
  ) {
    stop("`dims` must contain whole numbers or NA.", call. = FALSE)
  }
  if (all(is.na(dims))) {
    stop("`dims` must change at least one dimension.", call. = FALSE)
  }
  if (!relative && any(dims < 0, na.rm = TRUE)) {
    stop("Absolute dimensions must be nonnegative.", call. = FALSE)
  }

  values <- vapply(
    seq_along(dims),
    function(i) {
      value <- dims[i]
      if (is.na(value)) {
        return("")
      }
      if (relative) {
        sprintf("%+0.0f", value)
      } else {
        sprintf("%.0f", value)
      }
    },
    character(1)
  )
  object <- paste(
    c(if (!is.null(file)) sprintf('"%s"', file), sprintf('"%s"', path)),
    collapse = " "
  )
  script <- sprintf(
    'ALTER DIMENSION %s TO %s',
    object,
    paste(values, collapse = ", ")
  )
  execute_hql(script)
  invisible(path)
}
