skip_if_no_hql <- function() {
  skip_on_cran()
  if (isTRUE(hql_is_loaded())) {
    return(invisible(TRUE))
  }
  ok <- tryCatch(
    {
      hql_load()
      isTRUE(hql_is_loaded())
    },
    error = function(e) FALSE
  )
  if (!ok) {
    skip("Could not connect to HDFql")
  }
  invisible(TRUE)
}
