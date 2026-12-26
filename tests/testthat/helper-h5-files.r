with_hql_file <- function(file, code) {
  hql <- hql_connection("wrapper")

  # Always remove the temporary file.
  withr::defer(
    unlink(file),
    envir = environment(),
    priority = "last"
  )

  status <- hql$hdfql_execute(
    sprintf('CREATE AND USE FILE "%s"', file)
  )

  if (status != hql$HDFQL_SUCCESS) {
    stop(hql$hdfql_error_get_message(), call. = FALSE)
  }

  # Close the HDF5 file before deleting it.
  withr::defer(
    hql$hdfql_execute("CLOSE FILE"),
    envir = environment(),
    priority = "first"
  )

  force(code)

  invisible(file)
}


defer_hql_cleanup <- function(files, envir = parent.frame()) {
  hql <- hql_connection("wrapper")

  withr::defer(
    unlink(files),
    envir = envir,
    priority = "last"
  )

  withr::defer(
    {
      for (file in rev(files)) {
        script <- sprintf('CLOSE FILE "%s"', file)
        status <- hql$hdfql_execute(script)

        if (status != hql$HDFQL_SUCCESS) {
          warning(
            "Failed to close HDFql file '",
            file,
            "': ",
            hql$hdfql_error_get_message(),
            call. = FALSE
          )
        }
      }
    },
    envir = envir,
    priority = "first"
  )

  invisible(NULL)
}
