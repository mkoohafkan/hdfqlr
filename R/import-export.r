#' Format HDFql Import Options
#'
#' @param format External file format.
#' @param ... Format-specific arguments.
#' @return Character scalar containing the HDFql option clause.
#'
#' @section Text options:
#' - `separator`: Character scalar specifying the separator between
#'   elements. Defaults to `","`.
#' - `skip`: Nonnegative integer specifying the number of initial
#'   lines to skip.
#'
#' @section Binary options:
#' - `skip`: Nonnegative integer specifying the number of initial
#'   bytes to skip.
#'
#' @section Excel options:
#' - `sheet`: Character scalar identifying the worksheet.
#' - `skip`: Nonnegative integer specifying the number of initial
#'   cells to skip.
#'
#' @keywords internal
format_import_options <- function(format, ...) {
  dots <- list(...)
  if (
    length(dots) &&
      (is.null(names(dots)) ||
        anyNA(names(dots)) ||
        any(!nzchar(names(dots))) ||
        anyDuplicated(names(dots)))
  ) {
    stop("Import options must be uniquely named.", call. = FALSE)
  }
  allowed <- switch(
    format,
    text = c("separator", "skip"),
    binary = "skip",
    excel = c("sheet", "skip")
  )
  unknown <- setdiff(names(dots), allowed)
  if (length(unknown)) {
    stop(
      "Unsupported ",
      format,
      " import option: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  out <- character()
  if (!is.null(dots$separator)) {
    x <- dots$separator
    stopifnot(
      is.character(x),
      length(x) == 1L,
      !is.na(x),
      nzchar(x),
      !grepl('"', x, fixed = TRUE)
    )
    out <- c(out, sprintf('SEPARATOR "%s"', x))
  }
  if (!is.null(dots$sheet)) {
    x <- dots$sheet
    stopifnot(
      is.character(x),
      length(x) == 1L,
      !is.na(x),
      nzchar(x),
      !grepl('"', x, fixed = TRUE)
    )
    out <- c(out, sprintf('SHEET "%s"', x))
  }
  if (!is.null(dots$skip)) {
    x <- dots$skip
    stopifnot(
      is.numeric(x),
      length(x) == 1L,
      !is.na(x),
      is.finite(x),
      x >= 0,
      x == floor(x),
      x <= .Machine$integer.max
    )
    out <- c(out, sprintf('SKIP %.0f', x))
  }
  paste(out, collapse = " ")
}


#' Format HDFql Emport Options
#'
#' @param format External file format.
#' @param ... Format-specific arguments.
#' @return Character scalar containing the HDFql option clause.
#'
#' @section Text options:
#' - `separator`: Character scalar specifying the separator.
#' - `split`: Number of elements per line.
#'
#' @section Binary options:
#' No additional options.
#'
#' @section Excel options:
#' - `sheet`: Worksheet name.
#' - `split`: Number of elements per row.
#'
#' @keywords internal
format_export_options <- function(format, ...) {
  dots <- list(...)
  if (
    length(dots) &&
      (is.null(names(dots)) ||
        anyNA(names(dots)) ||
        any(!nzchar(names(dots))) ||
        anyDuplicated(names(dots)))
  ) {
    stop("Export options must be uniquely named.", call. = FALSE)
  }
  allowed <- switch(
    format,
    text = c("separator", "split"),
    binary = character(),
    excel = c("sheet", "split")
  )
  unknown <- setdiff(names(dots), allowed)
  if (length(unknown)) {
    stop(
      "Unsupported ",
      format,
      " export option: ",
      paste(unknown, collapse = ", "),
      call. = FALSE
    )
  }
  out <- character()
  if (!is.null(dots$separator)) {
    x <- dots$separator
    stopifnot(
      is.character(x),
      length(x) == 1L,
      !is.na(x),
      nzchar(x),
      !grepl('"', x, fixed = TRUE)
    )
    out <- c(out, sprintf('SEPARATOR "%s"', x))
  }
  if (!is.null(dots$sheet)) {
    x <- dots$sheet
    stopifnot(
      is.character(x),
      length(x) == 1L,
      !is.na(x),
      nzchar(x),
      !grepl('"', x, fixed = TRUE)
    )
    out <- c(out, sprintf('SHEET "%s"', x))
  }
  if (!is.null(dots$split)) {
    x <- dots$split
    stopifnot(
      is.numeric(x),
      length(x) == 1L,
      !is.na(x),
      is.finite(x),
      x >= 0,
      x == floor(x),
      x <= .Machine$integer.max
    )
    out <- c(out, sprintf('SPLIT %.0f', x))
  }
  paste(out, collapse = " ")
}


#' Import External File Data into an HDF5 Object
#'
#' @param path Path to an existing HDF5 dataset or attribute.
#' @param source Path to the external file.
#' @param otype Optional `"DATASET"` or `"ATTRIBUTE"` qualifier.
#' @param format One of "text" or "binary".
#'   "Excel" format is not currently supported.
#' @param ... Additional options determined by `format`.
#' @return Invisibly, path.
#'
#' @inheritSection format_import_options Text options
#' @inheritSection format_import_options Binary options
#' @inheritSection format_import_options Excel options
#'
#' @keywords internal
import_data <- function(
  path,
  source,
  otype = NULL,
  format = c("text", "binary", "excel"),
  ...
) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path),
    !grepl('"', path, fixed = TRUE),
    is.character(source),
    length(source) == 1L,
    !is.na(source),
    nzchar(source),
    !grepl('"', source, fixed = TRUE)
  )
  format <- match.arg(format)
  if (format == "excel") {
    # requires the optional libxl library
    stop(
      "Excel import/export is not currently supported.",
      call. = FALSE
    )
  }
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  options <- format_import_options(format, ...)
  kind <- switch(
    format,
    text = "TEXT FILE",
    binary = "BINARY FILE",
    excel = "EXCEL FILE"
  )
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  script <- sprintf(
    'INSERT INTO%s "%s" VALUES FROM %s "%s"%s',
    qualifier,
    path,
    kind,
    source,
    if (nzchar(options)) paste0(" ", options) else ""
  )
  execute_hql(script)
  invisible(path)
}


#' Export HDF5 Object Data to an External File
#'
#' @param path Dataset or attribute path.
#' @param destination External file path.
#' @param otype Optional DATASET or ATTRIBUTE qualifier.
#' @param format One of "text" or "binary".
#'   "Excel" format is not currently supported.
#' @param truncate Overwrite existing output rather than append.
#' @param ... Additional options determined by `format`.
#' @return Invisibly, destination.
#'
#' @inheritSection format_export_options Text options
#' @inheritSection format_export_options Binary options
#' @inheritSection format_export_options Excel options
#'
#' @keywords internal
export_data <- function(
  path,
  destination,
  otype = NULL,
  format = c("text", "binary", "excel"),
  truncate = FALSE,
  ...
) {
  stopifnot(
    is.character(path),
    length(path) == 1L,
    !is.na(path),
    nzchar(path),
    !grepl('"', path, fixed = TRUE),
    is.character(destination),
    length(destination) == 1L,
    !is.na(destination),
    nzchar(destination),
    !grepl('"', destination, fixed = TRUE),
    is.logical(truncate),
    length(truncate) == 1L,
    !is.na(truncate)
  )
  format <- match.arg(format)
  if (format == "excel") {
    # requires the optional libxl library
    stop(
      "Excel import/export is not currently supported.",
      call. = FALSE
    )
  }
  if (!is.null(otype)) {
    otype <- match.arg(otype, c("DATASET", "ATTRIBUTE"))
  }
  options <- format_export_options(format, ...)
  kind <- switch(
    format,
    text = "TEXT FILE",
    binary = "BINARY FILE",
    excel = "EXCEL FILE"
  )
  qualifier <- if (is.null(otype)) "" else paste0(" ", otype)
  script <- sprintf(
    'SELECT FROM%s "%s" INTO %s%s "%s"%s',
    qualifier,
    path,
    if (truncate) "TRUNCATE " else "",
    kind,
    destination,
    if (nzchar(options)) paste0(" ", options) else ""
  )
  execute_hql(script)
  invisible(destination)
}
