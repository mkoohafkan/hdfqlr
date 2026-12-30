skip_if_no_hql()

test_that("create_group() creates nested groups and supports truncation", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(create_group("parent/child"), "parent/child")
    expect_error(create_group("parent/child"))
    expect_identical(
      create_group("parent/child", truncate = TRUE),
      "parent/child"
    )
  })
})


test_that("create_dataset() creates scalar and array datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(create_dataset("scalar", "INT"), "scalar")
    expect_identical(
      create_dataset("matrix", "DOUBLE", c(2L, 3L)),
      "matrix"
    )
    expect_error(create_dataset("matrix", "DOUBLE", c(2L, 3L)))
    expect_identical(
      create_dataset(
        "matrix",
        "DOUBLE",
        c(3L, 2L),
        truncate = TRUE
      ),
      "matrix"
    )
  })
})


test_that("create_attribute() creates attributes on groups and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_group("group")
    create_dataset("group/data", "INT", 3L)
    expect_identical(
      create_attribute("group/flag", "INT"),
      "group/flag"
    )
    expect_identical(
      create_attribute("group/data/scale", "DOUBLE"),
      "group/data/scale"
    )
    expect_error(create_attribute("group/flag", "INT"))
  })
})


test_that("create_*() rejects invalid creation specifications", {
  expect_error(create_group(""))
  expect_error(create_group("group", use = NA))
  expect_error(create_dataset("data", "NOT_A_TYPE"), "Unsupported")
  expect_error(create_dataset("data", "INT", c(2, -1)), "positive")
  expect_error(create_attribute("attr", "INT", 1.5), "positive")
  expect_error(
    create_attribute("attr", "INT", numeric()),
    "positive"
  )
})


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
  expect_error(create_soft_link(NA_character_, "target"))
  expect_error(create_soft_link("alias", ""))
  expect_error(create_external_link("alias", "", "target"))
  expect_error(create_external_link("alias", "file.h5", ""))
})
