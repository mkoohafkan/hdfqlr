skip_if_no_hql()

test_that("groups can be created, including nested groups", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(
      hql_create_group("parent/child"),
      "parent/child"
    )
    expect_error(hql_create_group("parent/child"))
    expect_identical(
      hql_create_group("parent/child", truncate = TRUE),
      "parent/child"
    )
  })
})


test_that("datasets can be created with scalar and array types", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(
      hql_create_dataset("scalar", "INT"),
      "scalar"
    )
    expect_identical(
      hql_create_dataset("matrix", "DOUBLE", c(2L, 3L)),
      "matrix"
    )
    expect_error(hql_create_dataset("matrix", "DOUBLE", c(2L, 3L)))
    expect_identical(
      hql_create_dataset(
        "matrix",
        "DOUBLE",
        c(3L, 2L),
        truncate = TRUE
      ),
      "matrix"
    )
  })
})


test_that("attributes can be created on groups and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    hql_create_group("group")
    hql_create_dataset("group/data", "INT", 3L)

    expect_identical(
      hql_create_attribute("group/flag", "INT"),
      "group/flag"
    )
    expect_identical(
      hql_create_attribute("group/data/scale", "DOUBLE"),
      "group/data/scale"
    )
    expect_error(hql_create_attribute("group/flag", "INT"))
  })
})


test_that("invalid creation specifications are rejected", {
  expect_error(hql_create_group(""))
  expect_error(hql_create_group("group", use = NA))
  expect_error(hql_create_dataset("data", "NOT_A_TYPE"), "Unsupported")
  expect_error(hql_create_dataset("data", "INT", c(2, -1)), "positive")
  expect_error(hql_create_attribute("attr", "INT", 1.5), "positive")
  expect_error(
    hql_create_attribute("attr", "INT", numeric()),
    "positive"
  )
})
