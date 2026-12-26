.onAttach <- function(libname, pkgname) {
  if (!isTRUE(getOption("hql.autoload", FALSE))) {
    packageStartupMessage("Run hql_load() to initialize.")
    return(invisible())
  }

  tryCatch(
    {
      hql_load()
      packageStartupMessage("HDFql native library loaded.")
    },
    error = function(e) {
      packageStartupMessage(
        "Automatic HDFql connection could not be completed: ",
        conditionMessage(e),
        ". Call hql_load() manually to retry."
      )
    }
  )
}
