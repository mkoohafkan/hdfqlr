skip_if_no_hql()

test_that("get_object_type() and get_data_type() identify HDF5 objects", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE GROUP "group1"')
    execute_hql('CREATE DATASET "dataset1" AS INT(3, 2)')
    execute_hql('CREATE ATTRIBUTE "attr1" AS DOUBLE')
    expect_identical(get_object_type("group1"), "HDFQL_GROUP")
    expect_identical(get_object_type("dataset1"), "HDFQL_DATASET")
    expect_identical(get_data_type("dataset1", "DATASET"), "HDFQL_INT")
    expect_identical(
      get_data_type("attr1", "ATTRIBUTE"),
      "HDFQL_DOUBLE"
    )
  })
})


test_that("get_dimension() distinguishes scalars and arrays", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "scalar" AS INT')
    execute_hql('CREATE DATASET "matrix" AS INT(3, 2)')
    expect_length(get_dimension("scalar", "DATASET"), 0L)
    expect_identical(
      get_dimension("matrix", "DATASET"),
      bit64::as.integer64(c(3, 2))
    )
    expect_identical(
      get_dimension("matrix", "DATASET", max = TRUE),
      bit64::as.integer64(c(3, 2))
    )
  })
})


test_that("get_size() and get_file_size() return integer64 byte counts", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "ints" AS INT(3)')
    execute_hql('CREATE ATTRIBUTE "letters" AS CHAR(3)')
    expect_identical(
      get_size("ints", "DATASET"),
      bit64::as.integer64(12)
    )
    expect_identical(
      get_size("letters", "ATTRIBUTE"),
      bit64::as.integer64(3)
    )
    expect_s3_class(get_file_size(), "integer64")
  })
})


test_that("get_charset() returns a recognized character set", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "letters" AS CHAR(3)')
    expect_in(
      get_charset("letters", "DATASET"),
      c("HDFQL_ASCII", "HDFQL_UTF8", "HDFQL_UNDEFINED")
    )
  })
})


test_that("get_object_names() filters groups and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE GROUP "grp"')
    execute_hql('CREATE DATASET "data" AS INT')
    expect_setequal(basename(get_object_names(otype = "GROUP")), "grp")
    expect_setequal(
      basename(get_object_names(otype = "DATASET")),
      "data"
    )
    expect_setequal(basename(get_object_names()), c("grp", "data"))
  })
})


test_that("get_object_names() lists children of a specified group", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE GROUP "parent"')
    execute_hql('CREATE GROUP "parent/child"')
    execute_hql('CREATE DATASET "parent/values" AS INT')
    expect_setequal(
      basename(get_object_names("parent", "GROUP")),
      "child"
    )
    expect_setequal(
      basename(get_object_names("parent", "DATASET")),
      "values"
    )
    expect_identical(
      get_object_names("parent", "DATASET"),
      get_object_names("parent/", "DATASET")
    )
  })
})


test_that("get_object_names() distinguishes attributes from datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "sample" AS INT')
    execute_hql('CREATE ATTRIBUTE "sample/label" AS CHAR(3)')
    expect_setequal(
      basename(get_object_names("sample", "ATTRIBUTE")),
      "label"
    )
    expect_setequal(
      basename(get_object_names(otype = "DATASET")),
      "sample"
    )
  })
})


test_that("get_object_names() returns character(0) for empty listings", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE GROUP "empty"')
    expect_identical(get_object_names("empty", "DATASET"), character())
    expect_identical(get_object_names("empty", "GROUP"), character())
  })
})


test_that("get_object_names() rejects unsupported where filtering", {
  expect_error(
    get_object_names(where = "TYPE == GROUP"),
    "SHOW WHERE is unsupported in HDFql 2.6.0"
  )
  expect_error(
    get_object_names("parent", "GROUP", where = "TYPE == GROUP"),
    "SHOW WHERE is unsupported in HDFql 2.6.0"
  )
})


test_that("get_object_names() validates path and object type", {
  expect_error(get_object_names("", "GROUP"))
  expect_error(get_object_names(NA_character_, "GROUP"))
  expect_error(get_object_names(otype = "FILE"))
})


test_that("get_object_members() reads enumeration metadata", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql(
      'CREATE DATASET "status" AS ENUMERATION(pending, running AS 10, complete AS 20)'
    )
    expect_identical(
      get_object_members("status", "DATASET"),
      list("pending", 0L, "running", 10L, "complete", 20L)
    )
    execute_hql(
      'CREATE ATTRIBUTE "quality" AS ENUMERATION(low AS 2, high AS 7)'
    )
    expect_identical(
      get_object_members("quality", "ATTRIBUTE"),
      list("low", 2L, "high", 7L)
    )
  })
})


test_that("get_object_members() rejects primitive objects", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "numbers" AS INT')
    expect_error(
      get_object_members("numbers", "DATASET"),
      "not an HDFql enumeration or compound"
    )
  })
})

test_that("get_object_members() reads compound metadata", {
  skip("Compound member metadata representation is not yet verified")
})
