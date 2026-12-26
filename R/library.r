#' Get HDFql Platform Details
#'
#' @return A list with archive platform and native library filename.
#' @keywords internal
hql_lib_platform <- function() {
  os <- tolower(Sys.info()[["sysname"]])
  if (.Machine$sizeof.pointer == 8L) {
    bits <- "64"
  } else if (.Machine$sizeof.pointer == 4L) {
    bits <- "32"
  } else {
    stop("Unsupported pointer size for HDFql.", call. = FALSE)
  }

  if (os == "windows") {
    return(list(
      archive_platform = paste0("Windows", bits),
      c_library = "HDFql_dll.dll",
      wrapper_library = "HDFqlR.dll",
      shared_library = "HDFqlR"
    ))
  }

  if (os == "linux") {
    return(list(
      archive_platform = paste0("Linux", bits),
      c_library = "libHDFql.so",
      wrapper_library = "libHDFqlR.so",
      shared_library = "libHDFqlR"
    ))
  }

  if (os == "darwin" && bits == "64") {
    return(list(
      archive_platform = "Darwin64",
      c_library = "libHDFql.dylib",
      wrapper_library = "libHDFqlR.dylib",
      shared_library = "libHDFqlR.dylib"
    ))
  }

  stop(
    "No supported serial HDFql archive for this operating system ",
    "and architecture: ",
    paste(os, bits, "bit"),
    call. = FALSE
  )
}


#' Get the Default HDFql Installation Directory
#'
#' @return A user-level directory.
#' @keywords internal
hql_lib_default_dir <- function() {
  if (.Platform$OS.type == "windows") {
    user_dir <- Sys.getenv("LOCALAPPDATA")
    if (!nzchar(user_dir)) {
      user_dir <- path.expand("~")
    }
    lib_path <- file.path(user_dir, "hdfqlr", "lib")
  } else {
    lib_path <- file.path(path.expand("~"), ".hdfqlr", "lib")
  }

  normalizePath(lib_path, winslash = "/", mustWork = FALSE)
}


#' Validate HDFql Installation
#'
#' Check that an HDFql installation contains the required
#' native libraries and R wrapper.
#'
#' @param path Directory containing the HDFql installation.
#' @return A named list of normalized paths to the HDFql
#'   libraries and R wrapper.
#' @keywords internal
hql_lib_validate <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    stop(
      "`path` must be a nonempty character scalar.",
      call. = FALSE
    )
  }

  path <- normalizePath(
    path,
    winslash = "/",
    mustWork = TRUE
  )

  if (!dir.exists(path)) {
    stop(
      "HDFql installation directory does not exist: ",
      path,
      call. = FALSE
    )
  }

  platform <- hql_lib_platform()

  files <- c(
    c_library = platform$c_library,
    wrapper_library = platform$wrapper_library,
    wrapper = "HDFql.R"
  )

  paths <- normalizePath(
    file.path(path, files),
    winslash = "/",
    mustWork = FALSE
  )
  names(paths) <- names(files)

  missing <- !file.exists(paths)

  if (any(missing)) {
    stop(
      "Incomplete HDFql installation at ",
      path,
      ":\n",
      paste0(
        "  - ",
        names(paths)[missing],
        ": ",
        basename(paths[missing]),
        collapse = "\n"
      ),
      call. = FALSE
    )
  }

  paths
}
