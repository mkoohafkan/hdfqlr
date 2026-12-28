#' Split HDFql Wrapper Sections
#'
#' @param file Path to installed `HDFql.R`.
#' @return Named list of source-line vectors.
#'
#' @keywords internal
hql_wrapper_sections <- function(file) {
  lines <- readLines(file, warn = FALSE)
  n <- length(lines)
  if (n < 3L) {
    stop("No HDFql wrapper section headers found.", call. = FALSE)
  }
  sep <- grepl("^[[:space:]]*#={5,}[[:space:]]*$", lines)
  title <- grepl("^[[:space:]]*#[[:space:]]*[^=[:space:]#].*$", lines)
  starts <- which(
    sep[seq_len(n - 2L)] &
      title[seq.int(2L, n - 1L)] &
      sep[seq.int(3L, n)]
  )
  if (!length(starts)) {
    stop("No HDFql wrapper section headers found.", call. = FALSE)
  }
  names <- trimws(sub(
    "^[[:space:]]*#[[:space:]]*",
    "",
    lines[starts + 1L]
  ))
  if (anyDuplicated(names)) {
    stop("Duplicate HDFql wrapper section titles.", call. = FALSE)
  }
  ends <- c(starts[-1L] - 1L, n)
  sections <- Map(function(a, b) lines[a:b], starts, ends)
  names(sections) <- names
  sections
}


#' Select HDFql Wrapper Source
#'
#' @param sections Named list returned by [hql_wrapper_sections()].
#' @return Character vector of selected source lines.
#'
#' @keywords internal
hql_wrapper_source <- function(sections) {
  required <- c(
    "CONSTANTS",
    "CLASSES",
    "GENERAL FUNCTIONS",
    "CURSOR FUNCTIONS",
    "VARIABLE FUNCTIONS"
  )
  missing <- setdiff(required, names(sections))
  if (length(missing)) {
    stop(
      "Missing HDFql sections: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  keep <- c(required, intersect("MPI FUNCTIONS", names(sections)))
  unlist(sections[keep], use.names = FALSE)
}


#' Explicit macro names used by hdfqlr.
#'
#' @param version The HDFql version string
#' @return Character vector of named constants.
#'
#' @keywords internal
.hql_integer_constants <- function(version) {
  if (version %in% c("2.6.0")) {
    c(
      "HDFQL_YES",
      "HDFQL_NO",
      "HDFQL_ENABLED",
      "HDFQL_DISABLED",
      "HDFQL_UNLIMITED",
      "HDFQL_UNDEFINED",
      "HDFQL_SUCCESS",
      "HDFQL_DIRECTORY",
      "HDFQL_FILE",
      "HDFQL_GROUP",
      "HDFQL_DATASET",
      "HDFQL_ATTRIBUTE",
      "HDFQL_SOFT_LINK",
      "HDFQL_EXTERNAL_LINK",
      "HDFQL_TINYINT",
      "HDFQL_UNSIGNED_TINYINT",
      "HDFQL_SMALLINT",
      "HDFQL_UNSIGNED_SMALLINT",
      "HDFQL_INT",
      "HDFQL_UNSIGNED_INT",
      "HDFQL_BIGINT",
      "HDFQL_UNSIGNED_BIGINT",
      "HDFQL_FLOAT",
      "HDFQL_DOUBLE",
      "HDFQL_CHAR",
      "HDFQL_OPAQUE",
      "HDFQL_BITFIELD",
      "HDFQL_ENUMERATION",
      "HDFQL_COMPOUND",
      "HDFQL_REFERENCE",
      "HDFQL_ASCII",
      "HDFQL_UTF8",
      "HDFQL_GLOBAL",
      "HDFQL_LOCAL",
      "HDFQL_INDEXED",
      "HDFQL_CONTIGUOUS",
      "HDFQL_COMPACT",
      "HDFQL_CHUNKED",
      "HDFQL_EARLY",
      "HDFQL_INCREMENTAL",
      "HDFQL_LATE",
      "HDFQL_LITTLE_ENDIAN",
      "HDFQL_BIG_ENDIAN",
      "HDFQL_FILL_DEFAULT",
      "HDFQL_FILL_UNDEFINED",
      "HDFQL_ERROR_PARSE",
      "HDFQL_ERROR_NOT_SPECIFIED",
      "HDFQL_ERROR_NOT_FOUND",
      "HDFQL_ERROR_NO_ACCESS",
      "HDFQL_ERROR_NOT_OPEN",
      "HDFQL_ERROR_INVALID_FILE",
      "HDFQL_ERROR_NOT_SUPPORTED",
      "HDFQL_ERROR_NOT_ENOUGH_SPACE",
      "HDFQL_ERROR_NOT_ENOUGH_MEMORY",
      "HDFQL_ERROR_ALREADY_EXISTS",
      "HDFQL_ERROR_EMPTY",
      "HDFQL_ERROR_FULL",
      "HDFQL_ERROR_BEFORE_FIRST",
      "HDFQL_ERROR_AFTER_LAST",
      "HDFQL_ERROR_OUTSIDE_LIMIT",
      "HDFQL_ERROR_NO_ADDRESS",
      "HDFQL_ERROR_UNEXPECTED_TYPE",
      "HDFQL_ERROR_UNEXPECTED_DATA_TYPE",
      "HDFQL_ERROR_UNEXPECTED_STORAGE_TYPE",
      "HDFQL_ERROR_DANGLING_LINK",
      "HDFQL_ERROR_NOT_REGISTERED",
      "HDFQL_ERROR_INVALID_REGULAR_EXPRESSION",
      "HDFQL_ERROR_UNKNOWN"
    )
  } else {
    stop("Unrecognized HDFql version: ", version, call. = FALSE)
  }
}


#' Normalize HDFql Constants
#'
#' Convert explicitly enumerated integer constants from the 2.6.0 C API
#' to R integer storage. Leave all other constants, including the version
#' string, unchanged. No type inference is performed on unlisted values.
#' @param wrapper Private wrapper environment.
#' @return Invisibly, the wrapper environment.
#'
#' @keywords internal
hql_normalize_constants <- function(wrapper) {
  version <- get0("HDFQL_VERSION", envir = wrapper, inherits = FALSE)
  if (!(version %in% hql_supported_versions())) {
    stop("Unsupported HDFql wrapper version: ", version, call. = FALSE)
  }
  missing <- setdiff(
    .hql_integer_constants(version),
    ls(wrapper, all.names = TRUE)
  )
  if (length(missing)) {
    stop(
      "Missing HDFql 2.6.0 constants: ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }
  for (name in .hql_integer_constants(version)) {
    value <- get(name, envir = wrapper, inherits = FALSE)
    if (
      !is.numeric(value) ||
        length(value) != 1L ||
        is.na(value) ||
        !is.finite(value) ||
        value != trunc(value) ||
        value < -.Machine$integer.max ||
        value > .Machine$integer.max
    ) {
      stop(
        "Invalid integer value for HDFql constant: ",
        name,
        call. = FALSE
      )
    }
    assign(name, as.integer(value), envir = wrapper)
  }
  invisible(wrapper)
}


#' Initialize HDFql R Wrapper
#'
#' @param file Path to installed `HDFql.R`.
#' @param shared_library Name of loaded HDFql R DLL.
#' @return Private environment containing wrapper definitions.
#'
#' @keywords internal
hql_initialize_wrapper <- function(file, shared_library) {
  if (
    !is.character(shared_library) ||
      length(shared_library) != 1L ||
      is.na(shared_library) ||
      !nzchar(shared_library)
  ) {
    stop("Invalid HDFql shared library name.", call. = FALSE)
  }
  definitions <- parse(
    text = hql_wrapper_source(hql_wrapper_sections(file)),
    keep.source = FALSE
  )
  wrapper <- new.env(parent = asNamespace("hdfqlr"))
  wrapper$hdfql_shared_library <- shared_library
  wrapper$setRefClass <- function(...) {
    methods::setRefClass(..., where = wrapper)
  }
  for (definition in definitions) {
    eval(definition, envir = wrapper)
  }
  hql_normalize_constants(wrapper)
  wrapper
}
