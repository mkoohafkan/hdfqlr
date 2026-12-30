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
#' @param dims Optional positive whole-number dimensions; NULL creates a scalar.
#' @param max_dims Maximum extents, defaulting to `dims`. Use `Inf` for unlimited.
#' @param layout NULL for automatic selection, or "contiguous", "compact", "chunked".
#' @param chunks Optional positive whole-number chunk dimensions; NULL lets HDFql choose.
#' @param compression NULL or "zlib".
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_dataset <- function(
  path,
  dtype,
  dims = NULL,
  max_dims = dims,
  layout = NULL,
  chunks = NULL,
  compression = NULL,
  truncate = FALSE
) {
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
  dtype <- create_type_sql(dtype)

  valid_dims <- function(x) {
    is.numeric(x) &&
      length(x) > 0L &&
      !anyNA(x) &&
      all(is.finite(x)) &&
      all(x >= 1) &&
      all(x == floor(x))
  }
  if (!is.null(dims) && !valid_dims(dims)) {
    stop("`dims` must contain positive whole numbers.", call. = FALSE)
  }
  if (is.null(dims)) {
    if (!missing(max_dims) && !is.null(max_dims)) {
      stop("`max_dims` requires `dims`.", call. = FALSE)
    }
    if (!is.null(chunks)) {
      stop("`chunks` requires `dims`.", call. = FALSE)
    }
  } else {
    if (
      is.null(max_dims) ||
        !is.numeric(max_dims) ||
        length(max_dims) != length(dims) ||
        anyNA(max_dims) ||
        any(max_dims < dims) ||
        any(max_dims != floor(max_dims))
    ) {
      stop(
        "`max_dims` must match `dims` and be >= initial dimensions (or Inf).",
        call. = FALSE
      )
    }
  }

  if (!is.null(layout)) {
    stopifnot(
      is.character(layout),
      length(layout) == 1L,
      !is.na(layout)
    )
    layout <- match.arg(
      tolower(layout),
      c("contiguous", "compact", "chunked")
    )
  }
  if (!is.null(chunks)) {
    if (
      !valid_dims(chunks) ||
        is.null(dims) ||
        length(chunks) != length(dims)
    ) {
      stop(
        "`chunks` must contain one positive whole number per dimension.",
        call. = FALSE
      )
    }
  }
  if (!is.null(compression)) {
    stopifnot(
      is.character(compression),
      length(compression) == 1L,
      !is.na(compression)
    )
    compression <- match.arg(tolower(compression), "zlib")
  }

  extendible <- !is.null(dims) && any(max_dims > dims)
  needs_chunked <- extendible ||
    !is.null(chunks) ||
    !is.null(compression)
  if (needs_chunked && !is.null(layout) && layout != "chunked") {
    stop(
      "Extendible, chunked, or compressed datasets require `layout = 'chunked'`.",
      call. = FALSE
    )
  }
  if (needs_chunked) {
    layout <- "chunked"
  }

  dimension_sql <- ""
  if (!is.null(dims)) {
    components <- vapply(
      seq_along(dims),
      function(i) {
        initial <- sprintf("%.0f", dims[i])
        maximum <- max_dims[i]
        if (maximum == dims[i]) {
          return(initial)
        }
        paste(
          initial,
          "TO",
          if (is.infinite(maximum)) {
            "UNLIMITED"
          } else {
            sprintf("%.0f", maximum)
          }
        )
      },
      character(1)
    )
    dimension_sql <- paste0(
      "(",
      paste(components, collapse = ", "),
      ")"
    )
  }

  prefix <- paste(
    c(
      "CREATE",
      if (truncate) "TRUNCATE",
      if (!is.null(layout)) toupper(layout)
    ),
    collapse = " "
  )
  if (!is.null(chunks)) {
    prefix <- paste0(
      prefix,
      "(",
      paste(sprintf("%.0f", chunks), collapse = ", "),
      ")"
    )
  }
  script <- sprintf(
    '%s DATASET "%s" AS %s%s%s',
    prefix,
    path,
    dtype,
    dimension_sql,
    if (!is.null(compression)) " ENABLE ZLIB" else ""
  )
  execute_hql(script)
  invisible(path)
}

#' Create an HDF5 Attribute
#'
#' @inheritParams create_group
#' @param dtype HDFql data type.
#' @param dims Optional positive whole-number dimensions.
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


#' Format a Primitive HDFql Data Type
#' @param dtype HDFql data type.
#' @return HDFql type specification.
#' @keywords internal
create_type_sql <- function(dtype) {
  stopifnot(is.character(dtype), length(dtype) == 1L, !is.na(dtype))
  dtype <- sub("^HDFQL_", "", toupper(dtype))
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
  gsub("_", " ", dtype, fixed = TRUE)
}


#' Create a Typed HDF5 Object
#'
#' @param kind Either DATASET or ATTRIBUTE.
#' @inheritParams create_attribute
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
  dtype <- create_type_sql(dtype)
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
