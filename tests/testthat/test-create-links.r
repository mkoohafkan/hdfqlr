test_that("create_link() creates hard links by default", {
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    create_dataset("original", "INT")

    expect_identical(
      create_link("alias", "/original"),
      "alias"
    )

    expect_identical(
      get_data_type("alias", "DATASET"),
      "HDFQL_INT"
    )

    expect_error(create_link("alias", "/original"))
    expect_error(create_link("missing_alias", "/missing"))
  })
})


test_that("create_external_link() references a dataset in another file", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))
  create_file(source, use = TRUE)
  create_dataset("original", "INT")
  close_file(path = source)
  with_hql_file(destination, {
    expect_identical(
      create_external_link("alias", source, "/original"),
      "alias"
    )
    expect_identical(get_data_type("alias", "DATASET"), "HDFQL_INT")
    expect_error(create_external_link("alias", source, "/original"))
  })
})

test_that("create_*_link() validates arguments", {
  expect_error(create_link("", "target"))
  expect_error(create_link("alias", NA_character_))
  expect_error(create_link(NA_character_, "target", type = "soft"))
  expect_error(create_link("alias", "", type = "soft"))
  expect_error(create_external_link("alias", "", "target"))
  expect_error(create_external_link("alias", "file.h5", ""))
})


test_that("create_dataset() creates chunked datasets with automatic chunks", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(
      create_dataset("data", "INT", c(2, 3), layout = "chunked"),
      "data"
    )
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(2, 3))
    )
  })
})


test_that("create_external_link() allows links to missing files", {
  tf <- tempfile(fileext = ".h5")
  missing <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    expect_identical(
      create_external_link("dangling", missing, "/original"),
      "dangling"
    )

    expect_setequal(
      basename(get_object_names(otype = "EXTERNAL LINK")),
      "dangling"
    )
  })
})


test_that("create_external_link() allows links to missing objects", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")

  withr::defer(unlink(c(source, destination)))

  create_file(source, use = FALSE)

  with_hql_file(destination, {
    expect_identical(
      create_external_link("dangling", source, "/missing"),
      "dangling"
    )

    expect_setequal(
      basename(get_object_names(otype = "EXTERNAL LINK")),
      "dangling"
    )
  })
})


test_that("create_link() supports links to groups", {
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    create_group("original")

    expect_identical(
      create_link("hard_alias", "/original"),
      "hard_alias"
    )
    expect_identical(
      create_link("soft_alias", "/original", type = "soft"),
      "soft_alias"
    )
    expect_identical(
      get_object_type("hard_alias"),
      "HDFQL_GROUP"
    )
    expect_identical(
      get_object_type("soft_alias"),
      c("HDFQL_GROUP", "HDFQL_SOFT_LINK")
    )
  })
})


test_that("create_external_link() supports links to groups", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")

  withr::defer(unlink(c(source, destination)))

  create_file(source, use = TRUE)
  create_group("original")
  close_file(path = source)

  with_hql_file(destination, {
    expect_identical(
      create_external_link("alias", source, "/original"),
      "alias"
    )

    expect_identical(
      get_object_type("alias"),
      c("HDFQL_GROUP", "HDFQL_EXTERNAL_LINK")
    )
  })
})
