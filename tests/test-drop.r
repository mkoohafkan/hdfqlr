skip_if_no_hql()

test_that("drop_object deletes datasets and attributes independently", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "sample" AS INT')
    execute_hql('CREATE ATTRIBUTE "sample" AS INT')
    expect_invisible(drop_object("sample", "ATTRIBUTE"))
    expect_identical(get_data_type("sample", "DATASET"), "HDFQL_INT")
    expect_error(get_data_type("sample", "ATTRIBUTE"))
    expect_invisible(drop_object("sample", "DATASET"))
    expect_error(get_data_type("sample", "DATASET"))
  })
})

test_that("drop_object deletes groups containing objects", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE GROUP "parent"')
    execute_hql('CREATE DATASET "parent/child" AS INT')
    expect_invisible(drop_object("parent", "GROUP"))
    expect_error(get_data_type("parent/child", "DATASET"))
  })
})

test_that("drop_object validates its arguments", {
  expect_error(drop_object(""))
  expect_error(drop_object(NA_character_))
  expect_error(drop_object("x", "FILE"))
})
