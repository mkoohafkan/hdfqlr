HQL_SUPPORTED_VERSIONS <- "2.6.0"

HQL_ARCHIVE_URL <- "https://www.hdfql.com/releases/"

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

  version <- match.arg(as.character(version), hql_supported_versions())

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
  extracted <- list.dirs(
    staging_path,
    recursive = FALSE,
    full.names = TRUE
  )
  if (length(extracted) != 1L) {
    stop(
      "Unexpected directory structure in HDFql archive ",
      archive_name,
      ".",
      call. = FALSE
    )
  }

  # find lib files
  lib_files <- list(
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
