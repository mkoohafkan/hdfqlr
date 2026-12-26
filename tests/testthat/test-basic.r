skip_if_no_hql()

test_that("plain execution reports native errors and success", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE GROUP "basic_group"'

    expect_null(execute_hql(script))
    expect_error(execute_hql(script))

    status <- execute_hql(script, stop.on.error = FALSE)

    expect_type(status, "integer")
    expect_identical(
      status,
      hql_connection("wrapper")$HDFQL_ERROR_ALREADY_EXISTS
    )
  })
})


test_that("registered integer memory round trips", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "numbers" AS INT(4)'
    expect_null(execute_hql(script))

    x <- c(3L, 5L, 8L, 13L)
    script <- 'INSERT INTO DATASET "numbers" VALUES'

    expect_null(execute_with_memory(script, x, "FROM"))

    script <- 'SELECT FROM DATASET "numbers"'

    expect_identical(
      execute_with_memory(script, integer(4), "INTO"),
      x
    )
  })
})


test_that("memory execution returns native errors when requested", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'SELECT FROM DATASET "missing_dataset"'
    expect_error(execute_with_memory(script, integer(1), "INTO"))

    status <- execute_with_memory(
      script,
      integer(1),
      "INTO",
      stop.on.error = FALSE
    )

    expect_type(status, "integer")
    expect_identical(
      status,
      hql_connection("wrapper")$HDFQL_ERROR_NOT_FOUND
    )
  })
})


test_that("cursor helper reads the current cursor", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE GROUP "cursor_group"'
    execute_hql(script)
    script <- 'SHOW GROUP'
    values <- get_cursor_values(script)

    expect_type(values, "character")
    expect_in("cursor_group", values)
  })
})


test_that("R and HDFql storage types use explicit defaults", {
  expect_identical(
    dtype_to_rtype("HDFQL_INT"),
    "integer"
  )
  expect_identical(
    dtype_to_rtype("HDFQL_DOUBLE"),
    "double"
  )
  expect_identical(
    rtype_to_dtype("integer"),
    "HDFQL_INT"
  )
  expect_identical(
    rtype_to_dtype("double"),
    "HDFQL_DOUBLE"
  )
  expect_identical(
    rtype_to_dtype("character"),
    "HDFQL_CHAR"
  )
  expect_null(rtype_to_dtype("logical", stop.on.error = FALSE))
  expect_error(rtype_to_dtype("logical"), "No corresponding")
  expect_error(dtype_to_rtype("HDFQL_UNDEFINED"), "No corresponding")
})


test_that("character byte conversion preserves padding and UTF-8 bytes", {
  expect_identical(
    int_to_char(c(65L, 66L, 0L, 32L)),
    "AB  "
  )
  expect_identical(
    int_to_char(c(65L, 66L, 0L, 32L), trim = TRUE),
    "AB"
  )
  expect_error(int_to_char(c(65L, 256L)), "byte values")

  bytes <- char_to_int(c("A", "BC"), width = 3L)
  expect_shape(bytes, dim = c(3L, 2L))
  expect_identical(
    apply(bytes, 2L, int_to_char, trim = TRUE),
    c("A", "BC")
  )
  expect_error(char_to_int("long", width = 2L), "accommodate")
  expect_error(char_to_int(NA_character_), "without missing")
})
