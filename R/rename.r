#' Rename or Move an HDF5 Object
#'
#' @param path Existing object path in the current HDF5 file.
#' @param new_path New object name or location within the same file.
#' @param otype Optional HDFql object type: GROUP, DATASET, ATTRIBUTE,
#'   LINK, SOFT LINK, or EXTERNAL LINK. NULL uses HDFql's default resolution.
#' @param truncate If TRUE, overwrite an existing destination (destructive).
#' @return Invisibly, `new_path`.
#'
#' @keywords internal
rename_object <- function(
  path,
  new_path,
  otype = NULL,
  truncate = FALSE
) {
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
  if (!is.null(otype)) {
    stopifnot(is.character(otype), length(otype) == 1L, !is.na(otype))
    otype <- toupper(gsub("_", " ", otype, fixed = TRUE))
    if (
      !otype %in%
        c(
          "GROUP",
          "DATASET",
          "ATTRIBUTE",
          "LINK",
          "SOFT LINK",
          "EXTERNAL LINK"
        )
    ) {
      stop("Unsupported object type: ", otype, call. = FALSE)
    }
  }
  verb <- paste(
    c("RENAME", if (truncate) "TRUNCATE", otype),
    collapse = " "
  )
  script <- sprintf('%s "%s" AS "%s"', verb, path, new_path)
  execute_hql(script)
  invisible(new_path)
}
