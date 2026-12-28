# These local helpers use the vendor API directly and fail on native errors.
api_execute <- function(hql, script) {
  status <- hql$hdfql_execute(script)
  if (status != hql$HDFQL_SUCCESS) {
    stop(script, ": ", hql$hdfql_error_get_message(), call. = FALSE)
  }
  invisible(NULL)
}

api_register <- function(hql, x, envir = parent.frame()) {
  id <- hql$hdfql_variable_register(x)
  if (id < 0L) {
    stop(hql$hdfql_error_get_message(), call. = FALSE)
  }
  withr::defer(
    {
      status <- hql$hdfql_variable_unregister(x)
      if (status != hql$HDFQL_SUCCESS) {
        warning(
          "Could not unregister native HDFql variable: ",
          hql$hdfql_error_get_message(),
          call. = FALSE
        )
      }
    },
    envir = envir
  )
  id
}
