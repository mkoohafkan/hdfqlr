skip_if_no_hql()

test_that("get_object_type returns the type of datasets and attributes", {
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


test_that("get_data_type returns dataset and attribute types and rejects invalid object types", {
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


test_that("get_data_type identifies CHAR attributes and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "char_attr" AS CHAR(3)')
    execute_hql('CREATE DATASET "char_dataset" AS CHAR(5)')

    expect_identical(
      get_data_type("char_attr", "ATTRIBUTE"),
      "HDFQL_CHAR"
    )
    expect_identical(
      get_data_type("char_dataset", "DATASET"),
      "HDFQL_CHAR"
    )
  })
})


test_that("get_dimension returns the dataset dimensions, including the maximum dimensions", {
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


test_that("get_size returns the dataset size", {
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
})


test_that("get_size returns the declared CHAR width for attributes and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "attr_one" AS CHAR(1)')
    execute_hql('CREATE ATTRIBUTE "attr_three" AS CHAR(3)')
    execute_hql('CREATE DATASET "ds_one" AS CHAR(1)')
    execute_hql('CREATE DATASET "ds_three" AS CHAR(3)')
    execute_hql('CREATE DATASET "ds_vector" AS CHAR(3, 2)')
    execute_hql('CREATE DATASET "ds_matrix" AS CHAR(4, 3, 2)')

    expect_identical(
      get_size("attr_one", "ATTRIBUTE"),
      bit64::as.integer64(1)
    )
    expect_identical(
      get_size("attr_three", "ATTRIBUTE"),
      bit64::as.integer64(3)
    )
    expect_identical(
      get_size("ds_one", "DATASET"),
      bit64::as.integer64(1)
    )
    expect_identical(
      get_size("ds_three", "DATASET"),
      bit64::as.integer64(3)
    )
    expect_identical(
      get_size("ds_vector", "DATASET"),
      bit64::as.integer64(6)
    )
    expect_identical(
      get_size("ds_matrix", "DATASET"),
      bit64::as.integer64(24)
    )
  })
})


test_that("get_file_size returns the file size", {
  hql <- hql_connection("wrapper")
  exdata <- system.file(
    "extdata",
    "example.h5",
    package = "hdfqlr",
    mustWork = TRUE
  )
  execute_hql(sprintf('USE READONLY FILE "%s"', exdata))
  withr::defer(execute_hql(sprintf('CLOSE FILE "%s"', exdata)))

  expect_gt(
    as.numeric(get_file_size()),
    0
  )
  expect_gt(
    as.numeric(get_file_size(exdata)),
    0
  )
})


test_that("get_charset returns undefined for numeric datasets and attributes", {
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


test_that("get_attr_names includes the root attribute", {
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
