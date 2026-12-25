#' Split HDFql Wrapper Into Sections
#'
#' Identify sections delimited by the vendor's three-line comment headers.
#' The original source lines are preserved.
#'
#' @param file Path to the installed `HDFql.R` file.
#' @return A named list of character vectors, one per section.
#' @keywords internal
hql_wrapper_sections <- function(file) {
  lines <- readLines(file, warn = FALSE)
  n <- length(lines)
  if (n < 3L) {
    stop("HDFql wrapper has no recognizable section headers.", call. = FALSE)
  }

  separator <- grepl("^[[:space:]]*#={5,}[[:space:]]*$", lines)
  title_line <- grepl("^[[:space:]]*#[[:space:]]*[^=[:space:]#].*$", lines)
  starts <- which(
    separator[seq_len(n - 2L)] &
      title_line[seq.int(2L, n - 1L)] &
      separator[seq.int(3L, n)]
  )
  if (!length(starts)) {
    stop("HDFql wrapper has no recognizable section headers.", call. = FALSE)
  }

  titles <- trimws(sub("^[[:space:]]*#[[:space:]]*", "", lines[starts + 1L]))
  if (anyDuplicated(titles)) {
    stop("HDFql wrapper contains duplicate section titles: ",
         paste(unique(titles[duplicated(titles)]), collapse = ", "),
         call. = FALSE)
  }

  ends <- c(starts[-1L] - 1L, n)
  sections <- Map(function(first, last) lines[first:last], starts, ends)
  names(sections) <- titles
  sections
}

#' Select HDFql Wrapper Definitions
#'
#' Select the vendor sections containing constants, classes, and callable
#' functions, excluding native library loading and metadata refresh.
#'
#' @param sections Named list returned by [hql_wrapper_sections()].
#' @return Character vector containing selected source lines.
#' @keywords internal
hql_wrapper_source <- function(sections) {
  required <- c(
    "CONSTANTS",
    "CLASSES",
    "GENERAL FUNCTIONS",
    "CURSOR FUNCTIONS",
    "VARIABLE FUNCTIONS"
  )
  optional <- "MPI FUNCTIONS"
  missing <- setdiff(required, names(sections))
  if (length(missing)) {
    stop("HDFql wrapper is missing required sections: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  keep <- c(required, intersect(optional, names(sections)))
  unlist(sections[keep], use.names = FALSE)
}

#' Initialize HDFql R Wrapper
#'
#' Evaluate the selected vendor wrapper definitions in a private environment.
#' The vendor's `dyn.load()` section and final `cacheMetaData()` section are
#' deliberately not evaluated.
#'
#' @param file Path to the installed `HDFql.R` source file.
#' @param shared_library Name of the already loaded HDFql R DLL, as reported
#'   by its `DLLInfo` object.
#' @return A private environment containing the wrapper constants, classes,
#'   and functions. This environment must not be exported from the package.
#' @keywords internal
hql_initialize_wrapper <- function(file, shared_library) {
  if (!is.character(shared_library) || length(shared_library) != 1L ||
      is.na(shared_library) || !nzchar(shared_library)) {
    stop("`shared_library` must be a nonempty DLL name.", call. = FALSE)
  }

  sections <- hql_wrapper_sections(file)
  source_lines <- hql_wrapper_source(sections)
  # Parse all selected source before evaluating any of it.
  definitions <- parse(text = source_lines, keep.source = FALSE)

  wrapper <- new.env(parent = asNamespace("hdfqlr"))
  wrapper$hdfql_shared_library <- shared_library
  # Ensure reference-class definitions are registered in the mutable
  # wrapper environment, not the locked hdfqlr package namespace.
  wrapper$setRefClass <- function(...) {
    methods::setRefClass(..., where = wrapper)
  }
  for (definition in definitions) eval(definition, envir = wrapper)
  wrapper
}
