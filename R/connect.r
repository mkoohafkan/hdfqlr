# connection state for the current R session.
.hql_store <- function() {
  .state <- list(
    loaded = FALSE,
    path = NULL,
    libraries = NULL,
    dlls = NULL,
    wrapper = NULL
  )

  list(
    get = function() {
      .state
    },
    set = function(value) {
      .state <<- value
      invisible(NULL)
    },
    clear = function() {
      .state <<- list(
        loaded = FALSE,
        path = NULL,
        libraries = NULL,
        dlls = NULL,
        wrapper = NULL
      )
      invisible(NULL)
    }
  )
}
.store <- .hql_store()


#' Get HDFql Connection
#'
#' Retrieve the HDFql connection or a named component.
#'
#' @param name Optional connection component to retrieve.
#' @return The connection state or requested component.
#' @keywords internal
hql_connection <- function(name = NULL) {
  if (!hql_is_loaded()) {
    stop("HDFql is not loaded. Call hql_load() first.", call. = FALSE)
  }

  connection <- .store$get()
  if (is.null(name)) {
    return(connection)
  }

  name <- match.arg(name, names(connection), FALSE)
  connection[[name]]
}


#' HDFql Library Status
#'
#' Check whether HDFql has been initialized in the current R session.
#'
#' @return `TRUE` if HDFql has been loaded, `FALSE` otherwise.
#' @export
hql_is_loaded <- function() {
  isTRUE(.store$get()$loaded)
}


#' HDFql Load Requirement
#'
#' Stop if HDFql has not been loaded.
#'
#' @return Invisibly `NULL` on success.
#' @keywords internal
stop_not_loaded <- function() {
  if (!hql_is_loaded()) {
    stop("HDFql is not loaded. Call hql_load() first.", call. = FALSE)
  }
  invisible(NULL)
}


#' Load HDFql DLLs
#'
#' Load the native HDFql library and its R wrapper from a user installation.
#' The wrapper definitions are initialized privately without executing the
#' vendor wrapper's library-loading section.
#'
#' @param path Installation directory containing the HDFql libraries and
#'   `HDFql.R`. Defaults to [hql_lib_default_dir()].
#' @details Install the libraries with [hql_install_libs()] first.
#'   Calling this function repeatedly for the same installation is harmless.
#'   Switching installations in the same R session is not supported.
#'   Libraries are intentionally kept loaded while the R session is running,
#'   because native cursor finalizers may still need them.
#' @return Invisibly, the normalized installation directory.
#' @examples
#' \dontrun{
#' hql_install_libs()
#' hql_load()
#' hql_is_loaded()
#' }
#' @export
hql_load <- function(path = getOption("hql.lib")) {
  if (is.null(path)) {
    path <- hql_lib_default_dir()
  }
  # Validate contents and obtain canonical paths
  installation <- hql_lib_validate(path)
  libraries <- unname(installation[c("c_library", "wrapper_library")])
  directory <- dirname(libraries[[1L]])

  if (hql_is_loaded()) {
    connection <- hql_connection()
    if (identical(libraries, connection$libraries)) {
      return(invisible(directory))
    }
    stop(
      "Another HDFql installation is already loaded. Restart R to switch.",
      call. = FALSE
    )
  }

  # Check selected vendor source before modifying the process DLL state.
  sections <- hql_wrapper_sections(installation[["wrapper"]])
  parse(text = hql_wrapper_source(sections), keep.source = FALSE)

  dlls <- list()
  committed <- FALSE
  on.exit(
    {
      if (!committed) {
        for (dll in rev(dlls)) {
          try(dyn.unload(dll[["path"]]), silent = TRUE)
        }
      }
    },
    add = TRUE
  )

  # The native C library must be loaded before the R wrapper library.
  for (lib in libraries) {
    dlls[[length(dlls) + 1L]] <- dyn.load(
      lib,
      local = FALSE,
      now = TRUE
    )
  }

  wrapper <- initialize_wrapper(
    installation[["wrapper"]],
    dlls[[2L]][["name"]]
  )

  # Publish a complete connection only after successful initialization.
  .store$set(list(
    loaded = TRUE,
    path = directory,
    libraries = libraries,
    dlls = dlls,
    wrapper = wrapper
  ))
  committed <- TRUE
  invisible(directory)
}
