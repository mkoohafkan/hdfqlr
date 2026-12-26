# Build inst/example/exdata.h5 from the HDFql 2.6.0 R API example.

devtools::load_all()
hdfqlr::hql_load()

hql <- hdfqlr:::hql_connection("wrapper")
output <- file.path("inst", "example", "exdata.h5")

# Avoid overwriting an existing fixture silently.
if (file.exists(output)) {
  stop("Example file already exists: ", output, call. = FALSE)
}

execute <- function(script) {
  status <- hql$hdfql_execute(script)
  if (status != hql$HDFQL_SUCCESS) {
    stop(
      "HDFql failed for: ",
      script,
      "\n",
      hql$hdfql_error_get_message(),
      call. = FALSE
    )
  }
  invisible(NULL)
}

created <- FALSE
opened <- FALSE
tryCatch(
  {
    script <- sprintf('CREATE FILE "%s"', output)
    execute(script)
    created <- TRUE

    script <- sprintf('USE FILE "%s"', output)
    execute(script)
    opened <- TRUE

    # The example's FLOAT attribute with initial value 12.4.
    script <- 'CREATE ATTRIBUTE "example_attribute" AS FLOAT VALUES(12.4)'
    execute(script)

    # The example's 3 x 2 INT dataset with values 1 through 6.
    script <- 'CREATE DATASET "example_dataset" AS INT(3, 2)'
    execute(script)

    values <- matrix(as.integer(1:6), nrow = 3L, ncol = 2L)
    status <- hql$hdfql_variable_register(values)
    if (status != hql$HDFQL_SUCCESS) {
      stop(
        "Could not register example values: ",
        hql$hdfql_error_get_message(),
        call. = FALSE
      )
    }
    tryCatch(
      {
        number <- hql$hdfql_variable_get_number(values)
        if (number < 0) {
          stop("Could not get HDFql variable number.", call. = FALSE)
        }
        script <- sprintf(
          'INSERT INTO "example_dataset" VALUES FROM MEMORY %s',
          number
        )
        execute(script)
      },
      finally = {
        hql$hdfql_variable_unregister(values)
      }
    )

    script <- 'FLUSH'
    execute(script)
    script <- sprintf('CLOSE FILE "%s"', output)
    execute(script)
    opened <- FALSE
  },
  error = function(e) {
    if (opened) {
      script <- sprintf('CLOSE FILE "%s"', output)
      try(hql$hdfql_execute(script), silent = TRUE)
    }
    if (created) {
      unlink(output)
    }
    stop(e)
  }
)

message(
  "Created ",
  normalizePath(output, winslash = "/", mustWork = TRUE)
)
