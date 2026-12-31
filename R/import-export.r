#' Import External File Data into an HDF5 Object
#'
#' @param path Existing HDF5 dataset or attribute path.
#' @param source Path to an external text, binary, or Excel file.
#' @param otype Optional DATASET or ATTRIBUTE qualifier.
#' @param format External file format: text, binary, or excel.
#' @param separator Optional text separator; NULL uses HDFql's default.
#' @param skip Number of initial lines, bytes, or cells to skip.
#' @param sheet Optional Excel sheet name.
#' @return Invisibly, `path`.
#' @keywords internal
import_data <- function(
  path,
  source,
  otype = NULL,
  format = c("text", "binary", "excel"),
  separator = NULL,
  skip = NULL,
  sheet = NULL
) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path),
    is.character(source),
    length(source) == 1L,
    !is.na(source),
    nzchar(source)
  )
  format <- match.arg(format)
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  if (!is.null(separator)) {
    stopifnot(
      format == "text",
      is.character(separator),
      length(separator) == 1L,
      !is.na(separator),
      nzchar(separator),
      !grepl('"', separator, fixed = TRUE)
    )
  }
  if (!is.null(sheet)) {
    stopifnot(
      format == "excel",
      is.character(sheet),
      length(sheet) == 1L,
      !is.na(sheet),
      nzchar(sheet),
      !grepl('"', sheet, fixed = TRUE)
    )
  }
  if (!is.null(skip)) {
    stopifnot(
      is.numeric(skip),
      length(skip) == 1L,
      !is.na(skip),
      is.finite(skip),
      skip >= 0,
      skip == floor(skip)
    )
  }
  stopifnot(
    !grepl('"', path, fixed = TRUE),
    !grepl('"', source, fixed = TRUE)
  )
  kind <- switch(
    format,
    text = "TEXT FILE",
    binary = "BINARY FILE",
    excel = "EXCEL FILE"
  )
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  options <- c(
    if (!is.null(separator)) {
      paste("SEPARATOR", sprintf('"%s"', separator))
    },
    if (!is.null(sheet)) paste("SHEET", sprintf('"%s"', sheet)),
    if (!is.null(skip)) paste("SKIP", sprintf("%.0f", skip))
  )
  script <- sprintf(
    'INSERT INTO%s "%s" VALUES FROM %s "%s"%s',
    qualifier,
    path,
    kind,
    source,
    if (length(options)) {
      paste0(" ", paste(options, collapse = " "))
    } else {
      ""
    }
  )
  execute_hql(script)
  invisible(path)
}


#' Export HDF5 Object Data to an External File
#'
#' @param path HDF5 dataset or attribute path.
#' @param destination External file path.
#' @param otype Optional DATASET or ATTRIBUTE qualifier.
#' @param format External file format: text, binary, or excel.
#' @param separator Optional text separator.
#' @param truncate If TRUE, overwrite the destination rather than append.
#' @param sheet Optional Excel sheet name.
#' @param split Optional number of elements per text/Excel output line.
#' @return Invisibly, `destination`.
#' @keywords internal
export_data <- function(
  path,
  destination,
  otype = NULL,
  format = c("text", "binary", "excel"),
  separator = NULL,
  truncate = FALSE,
  sheet = NULL,
  split = NULL
) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path),
    is.character(destination),
    length(destination) == 1L,
    !is.na(destination),
    nzchar(destination),
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )
  format <- match.arg(format)
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  if (!is.null(separator)) {
    stopifnot(
      format == "text",
      is.character(separator),
      length(separator) == 1L,
      !is.na(separator),
      nzchar(separator),
      !grepl('"', separator, fixed = TRUE)
    )
  }
  if (!is.null(sheet)) {
    stopifnot(
      format == "excel",
      is.character(sheet),
      length(sheet) == 1L,
      !is.na(sheet),
      nzchar(sheet),
      !grepl('"', sheet, fixed = TRUE)
    )
  }
  if (!is.null(split)) {
    stopifnot(
      format != "binary",
      is.numeric(split),
      length(split) == 1L,
      !is.na(split),
      is.finite(split),
      split >= 0,
      split == floor(split)
    )
  }
  stopifnot(
    !grepl('"', path, fixed = TRUE),
    !grepl('"', destination, fixed = TRUE)
  )
  kind <- switch(
    format,
    text = "TEXT FILE",
    binary = "BINARY FILE",
    excel = "EXCEL FILE"
  )
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  options <- c(
    if (!is.null(separator)) {
      paste("SEPARATOR", sprintf('"%s"', separator))
    },
    if (!is.null(sheet)) paste("SHEET", sprintf('"%s"', sheet)),
    if (!is.null(split)) paste("SPLIT", sprintf("%.0f", split))
  )
  script <- sprintf(
    'SELECT FROM%s "%s" INTO %s%s "%s"%s',
    qualifier,
    path,
    if (truncate) "TRUNCATE " else "",
    kind,
    destination,
    if (length(options)) {
      paste0(" ", paste(options, collapse = " "))
    } else {
      ""
    }
  )
  execute_hql(script)
  invisible(destination)
}
