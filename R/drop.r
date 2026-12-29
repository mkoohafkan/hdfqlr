#' Drop an HDF5 Object
#'
#' @param path Path of the object in the currently used HDF5 file.
#' @param otype Optional object qualifier (GROUP, DATASET, ATTRIBUTE,
#'   LINK, SOFT LINK, or EXTERNAL LINK). When NULL, HDFql resolves the type.
#' @return Invisibly NULL on success.
#' @keywords internal
drop_object <- function(path, otype = NULL) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path)
  )
  if (!is.null(otype)) {
    otype <- match.arg(
      otype,
      c(
        "GROUP",
        "DATASET",
        "ATTRIBUTE",
        "LINK",
        "SOFT LINK",
        "EXTERNAL LINK"
      )
    )
  }
  qualifier <- if (is.null(otype)) "" else paste0(otype, " ")
  script <- sprintf('DROP %s"%s"', qualifier, path)
  execute_hql(script)
}
