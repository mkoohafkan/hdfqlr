skip_if_no_hql()

test_that("integer dataset values round trip through memory", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "integers" AS INT(4)'
    execute_hql(script)
    x <- c(4L, 8L, 15L, 16L)
    expect_null(set_data(x, "integers", "DATASET"))
    expect_identical(as.vector(get_data("integers", "DATASET")), x)
  })
})

test_that("matrix values are written in HDFql dimension order", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "matrix" AS INT(3, 2)'
    execute_hql(script)
    x <- matrix(c(1L, 3L, 5L, 2L, 4L, 6L), nrow = 3L)
    expect_null(set_data(x, "matrix", "DATASET"))
    expect_identical(get_data("matrix", "DATASET"), x)
  })
})

test_that("double scalar attributes can be written", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE ATTRIBUTE "scale" AS DOUBLE'
    execute_hql(script)
    expect_null(set_data(12.5, "scale", "ATTRIBUTE"))
    expect_equal(as.numeric(get_data("scale", "ATTRIBUTE")), 12.5)
  })
})

test_that("character scalar values can be inserted", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE ATTRIBUTE "label" AS VARCHAR'
    execute_hql(script)
    expect_null(set_char_data("hello", "label", "ATTRIBUTE"))
    expect_identical(get_char_data("label", "ATTRIBUTE"), "hello")
  })
})

test_that("type and length mismatches fail before insertion", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "numbers" AS INT(3)'
    execute_hql(script)
    expect_error(set_data(c(1, 2, 3), "numbers"), "does not match")
    expect_error(set_data(1:2, "numbers"), "length")
    expect_error(
      set_char_data(c("a", "b"), "numbers"),
      "Input length does not match"
    )
  })
})


test_that("character vectors and arrays can be inserted", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "labels" AS VARCHAR(3)'
    execute_hql(script)
    x <- c("alpha", "beta", "gamma")
    expect_null(set_data(x, "labels", "DATASET"))
    expect_identical(as.vector(get_char_data("labels", "DATASET")), x)

    script <- 'CREATE DATASET "grid" AS VARCHAR(2, 2)'
    execute_hql(script)
    grid <- matrix(c("one", "three", "two", "four"), nrow = 2L)
    expect_null(set_data(grid, "grid", "DATASET"))
    expect_setequal(
      as.vector(get_char_data("grid", "DATASET")),
      as.vector(grid)
    )
  })
})


test_that("embedded quotes survive character insertion", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE ATTRIBUTE "quotation" AS CHAR(11)'
    execute_hql(script)
    x <- 'say "hello"'
    expect_null(set_char_data(x, "quotation", "ATTRIBUTE"))
    expect_identical(get_char_data("quotation", "ATTRIBUTE"), x)
  })
})
