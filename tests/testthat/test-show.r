skip_if_no_hql()

test_that("SHOW TYPE identifies the example dataset and attribute", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_identical(
    get_object_type("example_dataset"),
    "HDFQL_DATASET"
  )
  expect_identical(
    get_object_type("example_attribute"),
    "HDFQL_ATTRIBUTE"
  )
  expect_error(get_object_type("does_not_exist"))
})


test_that("SHOW DATA TYPE uses the documented keyword order", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_identical(
    get_data_type("example_dataset", "DATASET"),
    "HDFQL_INT"
  )
  expect_identical(
    get_data_type("example_attribute", "ATTRIBUTE"),
    "HDFQL_FLOAT"
  )
  expect_identical(
    get_data_type("example_dataset"),
    "HDFQL_INT"
  )
  expect_error(get_data_type("example_dataset", "GROUP"))
})


test_that("SHOW DIMENSION reports the example dataset shape", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_equal(
    as.numeric(get_dimension("example_dataset", "DATASET")),
    c(3, 2)
  )
  expect_equal(
    as.numeric(get_dimension("example_dataset", max = TRUE)),
    c(3, 2)
  )
})


test_that("SHOW SIZE distinguishes dataset and file sizes", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_equal(
    as.numeric(get_size("example_dataset", "DATASET")),
    24
  )
  expect_gt(
    as.numeric(get_file_size()),
    0
  )
  expect_gt(
    as.numeric(get_file_size(exdata)),
    0
  )
})


test_that("SHOW CHARSET reports undefined for numeric objects", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_identical(
    get_charset("example_dataset", "DATASET"),
    "HDFQL_UNDEFINED"
  )
  expect_identical(
    get_charset("example_attribute", "ATTRIBUTE"),
    "HDFQL_UNDEFINED"
  )
})


test_that("SHOW ATTRIBUTE lists the example root attribute", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_in("example_attribute", get_attr_names())
})
