#' Create an HDF5 File
#'
#' @param path Path to an HDF5 file.
#' @param use If TRUE, make the newly created file current.
#' @return Invisibly, `path`.
#'
#' @keywords internal
hql_create_file <- function(path, use = TRUE) {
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
  verb <- if (use) "CREATE AND USE FILE" else "CREATE FILE"
  script <- sprintf('%s "%s"', verb, path)
  execute_hql(script)
  invisible(path)
}


#' Open an HDF5 File
#'
#' @inheritParams hql_create_file
#' @param readonly Open the file without write permissions.
#' @return Invisibly, `path`.
#'
#' @keywords internal
hql_use_file <- function(path, readonly = FALSE) {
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
#' @param all If TRUE, close all open files; otherwise close the current file.
#' @return Invisibly NULL.
#'
#' @keywords internal
hql_close_file <- function(all = FALSE) {
  stopifnot(is.logical(all), length(all) == 1L, !is.na(all))
  script <- if (all) "CLOSE ALL FILE" else "CLOSE FILE"
  execute_hql(script)
  invisible(NULL)
}


#' Flush the Current HDF5 File
#'
#' @return Invisibly NULL.
#'
#' @keywords internal
hql_flush_file <- function() {
  script <- "FLUSH"
  execute_hql(script)
  invisible(NULL)
}
