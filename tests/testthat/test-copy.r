skip_if_no_hql()

test_that("copy_object() copies datasets without removing the source", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("original", "INT", 3L)
    expect_identical(copy_object("original", "duplicate"), "duplicate")
    expect_identical(get_data_type("original", "DATASET"), "HDFQL_INT")
    expect_identical(get_data_type("duplicate", "DATASET"), "HDFQL_INT")
    expect_identical(
      get_dimension("duplicate", "DATASET"),
      bit64::as.integer64(3)
    )
  })
})


test_that("copy_object() copies groups with their contents", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("parent/values", "DOUBLE")
    expect_identical(
      copy_object("parent", "copy", otype = "GROUP"),
      "copy"
    )
    expect_identical(
      get_data_type("copy/values", "DATASET"),
      "HDFQL_DOUBLE"
    )
    expect_identical(
      get_data_type("parent/values", "DATASET"),
      "HDFQL_DOUBLE"
    )
  })
})


test_that("copy_object() copies attributes", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("data", "INT")
    create_attribute("data/units", "CHAR", 4L)
    expect_identical(
      copy_object("data/units", "data/units_copy", otype = "ATTRIBUTE"),
      "data/units_copy"
    )
    expect_identical(
      get_data_type("data/units_copy", "ATTRIBUTE"),
      "HDFQL_CHAR"
    )
  })
})


test_that("copy_object() rejects existing destinations unless truncating", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("source", "INT")
    create_dataset("destination", "DOUBLE")
    expect_error(copy_object("source", "destination"))
    expect_identical(
      get_data_type("destination", "DATASET"),
      "HDFQL_DOUBLE"
    )
    expect_identical(
      copy_object("source", "destination", truncate = TRUE),
      "destination"
    )
    expect_identical(
      get_data_type("destination", "DATASET"),
      "HDFQL_INT"
    )
  })
})


test_that("copy_object() copies objects between files", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))
  create_file(source, use = TRUE)
  create_dataset("data", "INT")
  close_file(path = source)

  with_hql_file(destination, {
    expect_identical(
      copy_object("data", "from_source", file = source),
      "from_source"
    )
    expect_identical(
      get_data_type("from_source", "DATASET"),
      "HDFQL_INT"
    )

    create_dataset("local", "DOUBLE")
    expect_identical(
      copy_object("local", "from_destination", target_file = source),
      "from_destination"
    )
    expect_identical(
      copy_object(
        "local",
        "from_both",
        file = destination,
        target_file = source
      ),
      "from_both"
    )
  })

  use_file(source)
  withr::defer(close_file(path = source))
  expect_identical(
    get_data_type("from_destination", "DATASET"),
    "HDFQL_DOUBLE"
  )
  expect_identical(
    get_data_type("from_both", "DATASET"),
    "HDFQL_DOUBLE"
  )
})


test_that("copy_object() distinguishes a soft link from its target", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("original", "INT")
    create_link("alias", "/original", type = "soft")
    expect_identical(copy_object("alias", "data_copy"), "data_copy")
    expect_identical(get_data_type("data_copy", "DATASET"), "HDFQL_INT")
    expect_identical(
      copy_object("alias", "link_copy", otype = "SOFT LINK"),
      "link_copy"
    )
    expect_setequal(
      basename(get_object_names(otype = "SOFT LINK")),
      c("alias", "link_copy")
    )
  })
})


test_that("copy_object() validates arguments", {
  expect_error(copy_object("", "new"))
  expect_error(copy_object("old", NA_character_))
  expect_error(copy_object("old", "new", otype = "FILE"), "Unsupported")
  expect_error(copy_object("old", "new", file = ""))
  expect_error(copy_object("old", "new", target_file = NA_character_))
  expect_error(copy_object("old", "new", truncate = NA))
})
