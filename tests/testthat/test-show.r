skip_if_no_hql()

test_that("get_object_type returns the type of datasets and attributes", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "test_dataset" AS INT(1)')
    execute_hql('CREATE ATTRIBUTE "test_attribute" AS INT(1)')

    expect_identical(
      get_object_type("test_dataset"),
      "HDFQL_DATASET"
    )
    expect_identical(
      get_object_type("test_attribute"),
      "HDFQL_ATTRIBUTE"
    )
    expect_error(get_object_type("does_not_exist"))
  })
})


test_that("get_data_type returns dataset and attribute types and rejects invalid object types", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "int_dataset" AS INT(3, 2)')
    execute_hql('CREATE ATTRIBUTE "float_attribute" AS FLOAT')

    expect_identical(
      get_data_type("int_dataset", "DATASET"),
      "HDFQL_INT"
    )
    expect_identical(
      get_data_type("float_attribute", "ATTRIBUTE"),
      "HDFQL_FLOAT"
    )
    expect_identical(
      get_data_type("int_dataset"),
      "HDFQL_INT"
    )
    expect_error(get_data_type("int_dataset", "GROUP"))
  })
})


test_that("get_data_type identifies CHAR attributes and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "char_attribute" AS CHAR(3)')
    execute_hql('CREATE DATASET "char_dataset" AS CHAR(5)')

    expect_identical(
      get_data_type("char_attribute", "ATTRIBUTE"),
      "HDFQL_CHAR"
    )
    expect_identical(
      get_data_type("char_dataset", "DATASET"),
      "HDFQL_CHAR"
    )
  })
})


test_that("get_dimension returns dataset dimensions, including maximum dimensions", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "dimension_dataset" AS INT(3, 2)')

    expect_equal(
      as.numeric(get_dimension("dimension_dataset", "DATASET")),
      c(3, 2)
    )
    expect_equal(
      as.numeric(get_dimension("dimension_dataset", max = TRUE)),
      c(3, 2)
    )
  })
})


test_that("get_size returns the size of a dataset", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "size_dataset" AS INT(3, 2)')

    expect_identical(
      get_size("size_dataset", "DATASET"),
      bit64::as.integer64(24)
    )

    execute_hql('CREATE DATASET "size_dataset2" AS DOUBLE(3, 2)')
    expect_identical(
      get_size("size_dataset2", "DATASET"),
      bit64::as.integer64(48)
    )
  })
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


test_that("get_file_size returns the size of the current and specified file", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "file_size_dataset" AS INT(1)')

    expect_gt(as.numeric(get_file_size()), 0)
    expect_gt(as.numeric(get_file_size(tf)), 0)
  })
})


test_that("get_charset returns undefined for numeric datasets and attributes", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "numeric_dataset" AS INT(3, 2)')
    execute_hql('CREATE ATTRIBUTE "numeric_attribute" AS FLOAT')

    expect_identical(
      get_charset("numeric_dataset", "DATASET"),
      "HDFQL_UNDEFINED"
    )
    expect_identical(
      get_charset("numeric_attribute", "ATTRIBUTE"),
      "HDFQL_UNDEFINED"
    )
  })
})


test_that("get_attr_names includes a root attribute", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "root_attribute" AS CHAR(1)')

    expect_in("root_attribute", get_attr_names())
  })
})
