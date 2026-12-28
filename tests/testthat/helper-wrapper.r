write_test_wrapper <- function(sections) {
  file <- tempfile(fileext = ".R")
  lines <- unlist(
    lapply(names(sections), function(name) {
      c(
        "#====================",
        paste0("# ", name),
        "#====================",
        sections[[name]]
      )
    }),
    use.names = FALSE
  )
  writeLines(lines, file)
  file
}


make_test_constant_env <- function(version = "2.6.0", value = 1) {
  wrapper <- new.env(parent = emptyenv())
  wrapper$HDFQL_VERSION <- version

  for (name in .hql_integer_constants("2.6.0")) {
    assign(name, value, envir = wrapper)
  }

  wrapper
}


make_test_init_wrapper_file <- function(include_mpi = TRUE) {
  constants <- .hql_integer_constants("2.6.0")
  sections <- list(
    "CONSTANTS" = c(
      'HDFQL_VERSION <- "2.6.0"',
      sprintf("%s <- 1.0", constants)
    ),
    "CLASSES" = character(),
    "GENERAL FUNCTIONS" = 'wrapper_test_function <- function() "ok"',
    "CURSOR FUNCTIONS" = character(),
    "VARIABLE FUNCTIONS" = character()
  )

  if (include_mpi) {
    sections[["MPI FUNCTIONS"]] <- "# Optional MPI section"
  }

  write_test_wrapper(sections)
}
