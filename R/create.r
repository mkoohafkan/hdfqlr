#' Create an HDF5 Group
#'
#' @param path Name or path of the object within the current HDF5 file.
#' @param use If TRUE, make the newly created group current.
#' @param truncate If TRUE, replace an existing object (destructive).
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_group <- function(path, use = FALSE, truncate = FALSE) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(is.logical(use), length(use) == 1L, !is.na(use))
  stopifnot(
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )
  action <- paste(
    c("CREATE", if (truncate) "TRUNCATE", if (use) "AND USE", "GROUP"),
    collapse = " "
  )
  script <- sprintf('%s "%s"', action, path)
  execute_hql(script)
  invisible(path)
}


#' Create an HDF5 Dataset
#'
#' @inheritParams create_group
#' @param dtype HDFql data type, e.g. `"INT"` or `"DOUBLE"`.
#' @param dims Optional positive integer dimensions; NULL creates a scalar.
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_dataset <- function(
  path,
  dtype,
  dims = NULL,
  truncate = FALSE
) {
  create_typed_object("DATASET", path, dtype, dims, truncate)
}


#' Create an HDF5 Attribute
#'
#' @inheritParams create_dataset
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_attribute <- function(
  path,
  dtype,
  dims = NULL,
  truncate = FALSE
) {
  create_typed_object("ATTRIBUTE", path, dtype, dims, truncate)
}


#' Create a Typed HDF5 Object
#'
#' @param kind Either DATASET or ATTRIBUTE.
#' @inheritParams create_dataset
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_typed_object <- function(
  kind,
  path,
  dtype,
  dims = NULL,
  truncate = FALSE
) {
  kind <- match.arg(kind, c("DATASET", "ATTRIBUTE"))
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )
  stopifnot(is.character(dtype), length(dtype) == 1L, !is.na(dtype))
  dtype <- toupper(dtype)
  dtype <- sub("^HDFQL_", "", dtype)
  supported <- c(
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
    "VARCHAR"
  )
  if (!dtype %in% supported) {
    stop("Unsupported HDFql creation data type: ", dtype, call. = FALSE)
  }
  dtype <- gsub("_", " ", dtype, fixed = TRUE)
  if (!is.null(dims)) {
    if (
      !is.numeric(dims) ||
        !length(dims) ||
        anyNA(dims) ||
        any(!is.finite(dims)) ||
        any(dims < 1) ||
        any(dims != floor(dims))
    ) {
      stop("`dims` must contain positive whole numbers.", call. = FALSE)
    }
    dtype <- paste0(dtype, "(", paste(dims, collapse = ", "), ")")
  }
  action <- if (truncate) "CREATE TRUNCATE" else "CREATE"
  script <- sprintf('%s %s "%s" AS %s', action, kind, path, dtype)
  execute_hql(script)
  invisible(path)
}


#' Create a Link
#'
#' @param path Name or path of the new link in the current HDF5 file.
#' @param target Path of the referenced object.
#' @param type Create a "soft" or "hard" link.
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_link <- function(path, target, type = c("hard", "soft")) {
  type <- match.arg(type, c("hard", "soft"))
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.character(target),
    length(target) == 1L,
    !is.na(target),
    nzchar(target)
  )
  kind <- toupper(type)
  script <- sprintf('CREATE %s LINK "%s" TO "%s"', kind, path, target)

  execute_hql(script)
  invisible(path)
}


#' Create an External Link
#' @inheritParams create_link
#' @param file Path to the HDF5 file containing the target object.
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_external_link <- function(path, file, target) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.character(file),
    length(file) == 1L,
    !is.na(file),
    nzchar(file)
  )
  stopifnot(
    is.character(target),
    length(target) == 1L,
    !is.na(target),
    nzchar(target)
  )
  script <- sprintf(
    'CREATE EXTERNAL LINK "%s" TO "%s" "%s"',
    path,
    file,
    target
  )
  execute_hql(script)
  invisible(path)
}
