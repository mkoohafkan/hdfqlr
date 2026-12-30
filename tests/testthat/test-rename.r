skip_if_no_hql()

test_that("rename_object() renames datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("before", "INT")
    expect_identical(rename_object("before", "after"), "after")
    expect_identical(get_data_type("after", "DATASET"), "HDFQL_INT")
    expect_error(get_data_type("before", "DATASET"))
  })
})

test_that("rename_object() moves datasets into another group", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_group("destination")
    create_dataset("before", "DOUBLE")
    expect_identical(
      rename_object("before", "destination/after", otype = "DATASET"),
      "destination/after"
    )
    expect_identical(
      get_data_type("destination/after", "DATASET"),
      "HDFQL_DOUBLE"
    )
    expect_error(get_data_type("before", "DATASET"))
  })
})

test_that("rename_object() renames groups and attributes", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_group("before")
    create_dataset("before/data", "INT")
    expect_identical(
      rename_object("before", "after", otype = "GROUP"),
      "after"
    )
    expect_identical(
      get_data_type("after/data", "DATASET"),
      "HDFQL_INT"
    )
    create_attribute("after/data/old_attr", "DOUBLE")
    expect_identical(
      rename_object(
        "after/data/old_attr",
        "after/data/new_attr",
        otype = "ATTRIBUTE"
      ),
      "after/data/new_attr"
    )
    expect_identical(
      get_data_type("after/data/new_attr", "ATTRIBUTE"),
      "HDFQL_DOUBLE"
    )
    expect_error(get_data_type("after/data/old_attr", "ATTRIBUTE"))
  })
})

test_that("rename_object() rejects existing destinations unless truncating", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("source", "INT")
    create_dataset("destination", "DOUBLE")
    expect_error(rename_object("source", "destination"))
    expect_identical(get_data_type("source", "DATASET"), "HDFQL_INT")
    expect_identical(
      rename_object("source", "destination", truncate = TRUE),
      "destination"
    )
    expect_identical(
      get_data_type("destination", "DATASET"),
      "HDFQL_INT"
    )
    expect_error(get_data_type("source", "DATASET"))
  })
})

test_that("rename_object() renames soft links", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("target", "INT")
    create_link("old_link", "/target", type = "soft")
    expect_identical(
      rename_object("old_link", "new_link", otype = "SOFT LINK"),
      "new_link"
    )
    expect_setequal(
      basename(get_object_names(otype = "SOFT LINK")),
      "new_link"
    )
    expect_identical(get_data_type("new_link", "DATASET"), "HDFQL_INT")
  })
})


test_that("rename_object() and rename_file() validate arguments", {
  expect_error(rename_object("", "new"))
  expect_error(rename_object("old", NA_character_))
  expect_error(
    rename_object("old", "new", otype = "FILE"),
    "Unsupported"
  )
  expect_error(rename_object("old", "new", truncate = NA))
})
