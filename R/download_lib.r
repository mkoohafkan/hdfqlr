HQL_SUPPORTED_VERSIONS <- "2.6.0"

HQL_ARCHIVE_URL = "https://www.hdfql.com/releases/"

#' Supported HDFql Versions
#'
#' @return A vector of supported HDFql versions.
#' @export
hql_supported_versions <- function() {
  HQL_SUPPORTED_VERSIONS
}

#' Install HDFql
#'
#' Download and extract the serial HDFql distribution for the current
#' platform.
#'
#' @param install_path Directory to extract the library into. By default,
#'   this is under the user's local application data directory on Windows,
#'   or `~/.hdfql` on Linux and macOS.
#' @param version HDFql version to download.
#' @param overwrite If `FALSE`, fail if `install_path` already exists.
#' @return Invisibly, the directory containing the extracted distribution.
#' @export
hql_install_libs <- function(
  install_path,
  version = hql_supported_versions(),
  overwrite = TRUE
) {
  if (!requireNamespace("curl", quietly = TRUE)) {
    stop(
      "Package 'curl' must be installed to download HDFql.",
      call. = FALSE
    )
  }

  version = match.arg(as.character(version), hql_supported_versions())

  platform <- hql_lib_platform()

  if (missing(install_path)) {
    install_path <- hql_lib_default_dir()
  }

  install_path <- normalizePath(
    install_path,
    winslash = "/",
    mustWork = FALSE
  )

  if (dir.exists(install_path) && !isTRUE(overwrite)) {
    stop("Directory ", install_path, " already exists.", call. = FALSE)
  }

  archive_name <- paste0(
    "HDFql-",
    version,
    "_",
    platform$archive_platform,
    ".zip"
  )

  archive_url <- paste0(
    HQL_ARCHIVE_URL,
    version,
    "/",
    archive_name
  )

  archive <- tempfile(fileext = ".zip")
  on.exit(unlink(archive), add = TRUE)
  curl_get_hdfql(archive_url, path = archive)

  # Extract to a temporary directory first, so a failed download or
  # extraction doesn't leave a partial installation behind.
  staging_path <- tempfile("hdfql-install-")
  dir.create(staging_path)
  on.exit(unlink(staging_path, recursive = TRUE), add = TRUE)

  utils::unzip(archive, exdir = staging_path)

  # HDFql archives contain a top-level versioned directory.
  extracted <- list.dirs(staging_path, recursive = FALSE, full.names = TRUE)
  if (length(extracted) != 1L) {
    stop(
      "Unexpected directory structure in HDFql archive ",
      archive_name,
      ".",
      call. = FALSE
    )
  }

  # find lib files
  lib_files = list(
    c_library = list.files(
      file.path(extracted, "lib"),
      pattern = paste0("^", platform$c_library, "$"),
      recursive = TRUE,
      full.names = TRUE
    ),
    wrapper_library = list.files(
      extracted,
      pattern = paste0("^", platform$wrapper_library, "$"),
      recursive = TRUE,
      full.names = TRUE
    ),
    wrapper_script = list.files(
      extracted,
      pattern = "^HDFql.R$",
      recursive = TRUE,
      full.names = TRUE
    )
  )


  # Prepare installation
  candidate <- tempfile("hdfql-candidate-")
  dir.create(candidate)

  on.exit(
    unlink(candidate, recursive = TRUE),
    add = TRUE
  )

  if (!all(file.copy(lib_files, candidate))) {
    stop("Failed to prepare HDFql installation.", call. = FALSE)
  }
  hql_lib_validate(candidate)

  # Replace existing installation
  if (dir.exists(install_path)) {
    unlink(install_path, recursive = TRUE)
  }

  if (!dir.create(install_path, recursive = TRUE)) {
    stop("Cannot create installation directory.", call. = FALSE)
  }

  file.copy(list.files(candidate, full.names = TRUE), install_path)
  hql_lib_validate(install_path)

  invisible(install_path)
}


#' Perform an HTTP GET Request
#'
#' @param url Request URL.
#' @param path Optional file path for streaming the response body to disk.
#' @return A response returned by the `curl` package.
#' @keywords internal
curl_get_hdfql <- function(url, path = NULL) {
  response <- if (is.null(path)) {
    curl::curl_fetch_memory(url)
  } else {
    curl::curl_fetch_disk(url, path)
  }

  if (response$status_code >= 400L) {
    stop(
      "HTTP request failed with status ",
      response$status_code,
      " while downloading HDFql.",
      call. = FALSE
    )
  }

  response
}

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
    "and architecture: ", paste(os, bits, "bit"),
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
    lib_path = file.path(user_dir, "hdfqlr", "lib")
  } else {
    lib_path = file.path(path.expand("~"), ".hdfqlr", "lib")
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

  paths <- normalizePath(file.path(path, files),
    winslash = "/", mustWork = FALSE)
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
