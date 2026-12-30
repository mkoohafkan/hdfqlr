#' Create an HDF5 File
#'
#' @param path Path to an HDF5 file.
#' @param use If TRUE, make the newly created file current.
#' @param truncate If TRUE, overwrite an existing file, permanently
#'   deleting its contents.
#' @return Invisibly, `path`.
#'
#' @keywords internal
create_file <- function(path, use = TRUE, truncate = FALSE) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.logical(use),
    length(use) == 1L,
    !is.na(use)
  )
  stopifnot(
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )

  verb <- paste(
    "CREATE",
    if (truncate) "TRUNCATE",
    if (use) "AND USE",
    "FILE"
  )

  script <- sprintf('%s "%s"', verb, path)
  execute_hql(script)

  invisible(path)
}


#' Open an HDF5 File
#'
#' @inheritParams create_file
#' @param readonly Open the file without write permissions.
#' @return Invisibly, `path`.
#'
#' @keywords internal
use_file <- function(path, readonly = FALSE) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.logical(readonly),
    length(readonly) == 1L,
    !is.na(readonly)
  )
  verb <- if (readonly) "USE READONLY FILE" else "USE FILE"
  script <- sprintf('%s "%s"', verb, path)
  execute_hql(script)
  invisible(path)
}


#' Close HDF5 Files
#'
#' @param path Optional path to an open HDF5 file.
#'   If NULL, close the currently used file.
#' @param all If TRUE, close all open HDF5 files.
#' @return Invisibly NULL on success.
#'
#' @keywords internal
close_file <- function(path = NULL, all = FALSE) {
  if (!is.null(path)) {
    stopifnot(
      is.character(path),
      length(path) == 1L,
      !is.na(path),
      nzchar(path)
    )
  }

  stopifnot(
    is.logical(all),
    length(all) == 1L,
    !is.na(all)
  )

  if (all && !is.null(path)) {
    stop("Cannot specify both `path` and `all = TRUE`.", call. = FALSE)
  }

  script <- if (all) {
    "CLOSE ALL FILE"
  } else if (!is.null(path)) {
    sprintf('CLOSE FILE "%s"', path)
  } else {
    "CLOSE FILE"
  }

  execute_hql(script)
  invisible(NULL)
}


#' Flush the Current HDF5 File
#'
#' @return Invisibly NULL.
#'
#' @keywords internal
flush_file <- function() {
  script <- "FLUSH"
  execute_hql(script)
  invisible(NULL)
}


#' Drop an HDF5 File
#'
#' Permanently delete an existing HDF5 file.
#'
#' @param path Path to the HDF5 file.
#' @return Invisibly NULL on success.
#'
#' @keywords internal
drop_file <- function(path) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )

  script <- sprintf('DROP FILE "%s"', path)
  execute_hql(script)
}


#' Rename or Move an HDF5 File
#'
#' @param path Existing HDF5 file path.
#' @param new_path New HDF5 file path.
#' @param truncate If TRUE, overwrite an existing destination (destructive).
#' @return Invisibly, `new_path`.
#'
#' @keywords internal
rename_file <- function(path, new_path, truncate = FALSE) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.character(new_path),
    length(new_path) == 1L,
    !is.na(new_path),
    nzchar(new_path)
  )
  stopifnot(
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )
  verb <- if (truncate) "RENAME TRUNCATE FILE" else "RENAME FILE"
  script <- sprintf('%s "%s" AS "%s"', verb, path, new_path)
  execute_hql(script)
  invisible(new_path)
}


#' Copy an HDF5 File
#'
#' @param path Path to the source HDF5 file.
#' @param new_path Path to the destination HDF5 file.
#' @param truncate If TRUE, overwrite an existing destination file,
#'   permanently deleting its previous contents.
#' @return Invisibly, `new_path`.
#'
#' @keywords internal
copy_file <- function(path, new_path, truncate = FALSE) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  stopifnot(
    is.character(new_path),
    length(new_path) == 1L,
    !is.na(new_path),
    nzchar(new_path)
  )
  stopifnot(
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )

  verb <- if (truncate) "COPY TRUNCATE FILE" else "COPY FILE"
  script <- sprintf('%s "%s" TO "%s"', verb, path, new_path)

  execute_hql(script)
  invisible(new_path)
}
