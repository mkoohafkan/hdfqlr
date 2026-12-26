skip_if_no_hql()

test_that("integer dataset reads through registered memory", {
  exdata <- system.file(
    "example",
    "exdata.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  hql <- hql_connection("wrapper")
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  values <- get_data("example_dataset", "DATASET")
  expect_type(values, "integer")
  expect_identical(
    dim(values),
    c(3L, 2L)
  )
  expect_identical(
    values,
    matrix(1:6, nrow = 3, byrow = TRUE)
  )
})


test_that("transpose option changes array orientation", {
  exdata <- system.file(
    "example",
    "exdata.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  hql <- hql_connection("wrapper")
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  native <- get_data("example_dataset", transpose = FALSE)
  ordered <- get_data("example_dataset", transpose = TRUE)

  expect_identical(
    dim(native),
    c(2L, 3L)
  )
  expect_identical(dim(ordered), c(3L, 2L))
  expect_identical(aperm(native), ordered)
})


test_that("scalar float attribute can be read", {
  exdata <- system.file(
    "example",
    "exdata.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  hql <- hql_connection("wrapper")
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  value <- get_data("example_attribute", "ATTRIBUTE")
  expect_type(value, "double")
  expect_equal(value, 12.4, tolerance = 1e-5)
})


test_that("missing datasets fail with a native error", {
  exdata <- system.file(
    "example",
    "exdata.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  hql <- hql_connection("wrapper")
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_error(get_data("not_present", "DATASET"))
})
