# Native HDFql R API contract tests. Deliberately bypass hdfqlr's
# execute_with_memory(), get_data(), and set_data() implementations.
skip_if_no_hql()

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

api_read_char_cursor <- function(hql, kind, name) {
  script <- sprintf('SELECT FROM %s "%s"', kind, name)
  api_execute(hql, script)
  status <- hql$hdfql_cursor_first()
  if (status != hql$HDFQL_SUCCESS) {
    stop("Cannot position cursor.")
  }
  status <- hql$hdfql_subcursor_first()
  if (status != hql$HDFQL_SUCCESS) {
    stop("Cannot position subcursor.")
  }
  bytes <- integer()
  repeat {
    bytes <- c(bytes, hql$hdfql_subcursor_get_unsigned_tinyint())
    if (hql$hdfql_subcursor_next() != hql$HDFQL_SUCCESS) break
  }
  while (length(bytes) && tail(bytes, 1L) == 0L) {
    bytes <- head(bytes, -1L)
  }
  rawToChar(as.raw(bytes))
}

test_that("native CHAR direct values preserve bytes in attributes and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql <- hql_connection("wrapper")
    cases <- list(
      list("ATTRIBUTE", "attr_single", "A"),
      list("ATTRIBUTE", "attr_multi", "ABc"),
      list("DATASET", "ds_single", "A"),
      list("DATASET", "ds_multi", "ABc")
    )
    for (case in cases) {
      kind <- case[[1L]]
      name <- case[[2L]]
      value <- case[[3L]]
      script <- sprintf(
        'CREATE %s "%s" AS CHAR(%d) VALUES("%s")',
        kind,
        name,
        nchar(value, type = "bytes"),
        value
      )
      api_execute(hql, script)
      expect_identical(
        api_read_char_cursor(hql, kind, name),
        value,
        info = name
      )
    }
    script <- 'CREATE ATTRIBUTE "attr_quotes" AS CHAR(3) VALUES("\\\"B\\\"")'
    api_execute(hql, script)
    expect_identical(
      api_read_char_cursor(hql, "ATTRIBUTE", "attr_quotes"),
      '"B"'
    )
  })
})

test_that("native CHAR memory redirection round trips integer byte vectors", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql <- hql_connection("wrapper")
    cases <- list(
      list("ATTRIBUTE", "attr_single", "A"),
      list("ATTRIBUTE", "attr_multi", "ABc"),
      list("ATTRIBUTE", "attr_quotes", '"B"'),
      list("DATASET", "ds_single", "A"),
      list("DATASET", "ds_multi", "ABc")
    )
    for (case in cases) {
      kind <- case[[1L]]
      name <- case[[2L]]
      value <- case[[3L]]
      bytes <- as.integer(charToRaw(value))
      script <- sprintf(
        'CREATE %s "%s" AS CHAR(%d)',
        kind,
        name,
        length(bytes)
      )
      api_execute(hql, script)

      # Keep registration and use in the same scope, with guaranteed cleanup.
      local({
        id <- api_register(hql, bytes, envir = environment())
        script <- sprintf(
          'INSERT INTO %s "%s" VALUES FROM MEMORY %d',
          kind,
          name,
          id
        )
        api_execute(hql, script)
      })

      output <- integer(length(bytes))
      local({
        id <- api_register(hql, output, envir = environment())
        script <- sprintf(
          'SELECT FROM %s "%s" INTO MEMORY %d',
          kind,
          name,
          id
        )
        api_execute(hql, script)
      })
      expect_identical(rawToChar(as.raw(output)), value, info = name)
    }
  })
})

test_that("native INT memory transfer preserves integer values", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql <- hql_connection("wrapper")
    script <- 'CREATE DATASET "integers" AS INT(4)'
    api_execute(hql, script)
    x <- c(3L, 5L, 8L, 13L)
    local({
      id <- api_register(hql, x, envir = environment())
      script <- sprintf(
        'INSERT INTO DATASET "integers" VALUES FROM MEMORY %d',
        id
      )
      api_execute(hql, script)
    })
    y <- integer(4)
    local({
      id <- api_register(hql, y, envir = environment())
      script <- sprintf(
        'SELECT FROM DATASET "integers" INTO MEMORY %d',
        id
      )
      api_execute(hql, script)
    })
    expect_identical(y, x)
  })
})

test_that("native DOUBLE memory transfer preserves floating-point values", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql <- hql_connection("wrapper")
    script <- 'CREATE DATASET "doubles" AS DOUBLE(3)'
    api_execute(hql, script)
    x <- c(1.25, -2.5, 3.75)
    local({
      id <- api_register(hql, x, envir = environment())
      script <- sprintf(
        'INSERT INTO DATASET "doubles" VALUES FROM MEMORY %d',
        id
      )
      api_execute(hql, script)
    })
    y <- double(3)
    local({
      id <- api_register(hql, y, envir = environment())
      script <- sprintf(
        'SELECT FROM DATASET "doubles" INTO MEMORY %d',
        id
      )
      api_execute(hql, script)
    })
    expect_identical(y, x)
  })
})

test_that("native FLOAT scalar attribute can be read through cursor", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql <- hql_connection("wrapper")
    script <- 'CREATE ATTRIBUTE "float_attr" AS FLOAT VALUES(12.4)'
    api_execute(hql, script)
    script <- 'SELECT FROM ATTRIBUTE "float_attr"'
    api_execute(hql, script)
    expect_equal(hql$hdfql_cursor_first(), hql$HDFQL_SUCCESS)
    expect_equal(hql$hdfql_cursor_get_float(), 12.4, tolerance = 1e-5)
  })
})

test_that("native VARCHAR support", {
  skip(paste(
    "HDFql 2.6.0 NEWS documents broken FROM/INTO MEMORY support",
    "for variable-length data in the R wrapper."
  ))
})

test_that("CHAR multidimensional declaration exposes expected metadata", {
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    execute_hql(
      'CREATE DATASET "matrix_char" AS CHAR(3, 2, 2)'
    )

    dtype <- get_data_type("matrix_char", "DATASET")
    dims <- get_dimension("matrix_char", "DATASET")
    size <- get_size("matrix_char", "DATASET")

    expect_identical(dtype, "HDFQL_CHAR")

    print(list(
      dimensions = dims,
      size = size,
      element_count = if (length(dims)) prod(as.numeric(dims)) else 1
    ))
  })
})
