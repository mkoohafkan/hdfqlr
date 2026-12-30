#' Copy an HDF5 Object
#'
#' @param path Path of the source object within its HDF5 file.
#' @param new_path Path of the destination object within its HDF5 file.
#' @param otype Optional object type: GROUP, DATASET, ATTRIBUTE, LINK,
#'   SOFT LINK, or EXTERNAL LINK. NULL uses HDFql's default resolution.
#' @param file Optional source HDF5 filename; NULL uses the current file.
#' @param target_file Optional destination HDF5 filename; NULL uses the current file.
#' @param truncate If TRUE, overwrite an existing destination (destructive).
#' @return Invisibly, `new_path`.
#' @keywords internal
copy_object <- function(path, new_path, otype = NULL, file = NULL,
                        target_file = NULL, truncate = FALSE) {
  valid_string <- function(x) {
    is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  }
  stopifnot(valid_string(path), valid_string(new_path))
  if (!is.null(file)) stopifnot(valid_string(file))
  if (!is.null(target_file)) stopifnot(valid_string(target_file))
  stopifnot(is.logical(truncate), length(truncate) == 1L, !is.na(truncate))

  if (!is.null(otype)) {
    stopifnot(valid_string(otype))
    otype <- toupper(gsub("_", " ", otype, fixed = TRUE))
    if (!otype %in% c("GROUP", "DATASET", "ATTRIBUTE", "LINK",
                      "SOFT LINK", "EXTERNAL LINK")) {
      stop("Unsupported object type: ", otype, call. = FALSE)
    }
  }

  verb <- paste(c("COPY", if (truncate) "TRUNCATE", otype), collapse = " ")
  source <- paste(c(if (!is.null(file)) sprintf('"%s"', file),
                    sprintf('"%s"', path)), collapse = " ")
  destination <- paste(c(if (!is.null(target_file)) sprintf('"%s"', target_file),
                         sprintf('"%s"', new_path)), collapse = " ")
  script <- sprintf('%s %s TO %s', verb, source, destination)
  execute_hql(script)
  invisible(new_path)
}
