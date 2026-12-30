skip_if_no_hql()

test_that("alter_dimension() sets absolute dimensions", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql(
      'CREATE CHUNKED DATASET "data" AS INT(2 TO 10, 3 TO 10)'
    )
    expect_identical(alter_dimension("data", c(5, 6)), "data")
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(5, 6))
    )
    expect_identical(alter_dimension("data", c(3, 2)), "data")
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(3, 2))
    )
  })
})

test_that("alter_dimension() applies signed relative offsets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql(
      'CREATE CHUNKED DATASET "data" AS INT(4 TO 10, 5 TO 10)'
    )
    expect_identical(
      alter_dimension("data", c(2, -3), relative = TRUE),
      "data"
    )
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(6, 2))
    )
    expect_identical(
      alter_dimension("data", c(0, 1), relative = TRUE),
      "data"
    )
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(6, 3))
    )
  })
})

test_that("alter_dimension() preserves dimensions marked NA", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql(
      'CREATE CHUNKED DATASET "data" AS INT(2 TO 10, 3 TO 10, 4 TO 10)'
    )
    expect_identical(alter_dimension("data", c(NA, 5, NA)), "data")
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(2, 5, 4))
    )
    expect_identical(
      alter_dimension("data", c(1, NA, -2), relative = TRUE),
      "data"
    )
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(3, 5, 2))
    )
  })
})

test_that("alter_dimension() rejects nonchunked datasets and exceeded limits", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("fixed", "INT", 3L)
    execute_hql('CREATE CHUNKED DATASET "limited" AS INT(2 TO 5)')
    expect_error(alter_dimension("fixed", 4))
    expect_error(alter_dimension("limited", 6))
    expect_identical(
      get_dimension("limited", "DATASET"),
      bit64::as.integer64(2)
    )
  })
})

test_that("alter_dimension() works with an explicitly named file", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf))
  create_file(tf, use = TRUE)
  execute_hql('CREATE CHUNKED DATASET "data" AS INT(2 TO 10)')
  close_file(path = tf)

  expect_identical(alter_dimension("data", 7, file = tf), "data")

  use_file(tf)
  withr::defer(close_file(path = tf))
  expect_identical(
    get_dimension("data", "DATASET"),
    bit64::as.integer64(7)
  )
})

test_that("alter_dimension() accepts an absolute zero extent if HDFql supports it", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql(
      'CREATE CHUNKED DATASET "data" AS INT(2 TO 10, 3 TO 10)'
    )
    expect_identical(alter_dimension("data", c(0, 3)), "data")
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(0, 3))
    )
  })
})


test_that("alter_dimension() preserves rank with zero-sized dimensions", {
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    execute_hql(
      'CREATE CHUNKED DATASET "data" AS INT(2 TO 10, 3 TO 10)'
    )

    expect_invisible(
      alter_dimension("data", c(0, 3))
    )

    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(0, 3))
    )

    expect_error(
      set_data(c(1L, 2L, 3L), "data", "DATASET"),
      "Input length does not match"
    )
  })
})


test_that("alter_dimension() validates its arguments", {
  expect_error(alter_dimension("", 2))
  expect_error(alter_dimension("data", numeric()), "whole numbers")
  expect_error(
    alter_dimension("data", c(NA_real_, NA_real_)),
    "at least one"
  )
  expect_error(alter_dimension("data", -1), "nonnegative")
  expect_error(alter_dimension("data", 1.5), "whole numbers")
  expect_error(alter_dimension("data", Inf), "whole numbers")
  expect_error(alter_dimension("data", 2, relative = c(TRUE, FALSE)))
  expect_error(alter_dimension("data", 2, relative = NA))
  expect_error(alter_dimension("data", 2, file = ""))
})
