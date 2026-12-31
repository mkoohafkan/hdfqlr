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

test_that("create_dataset() creates extendible datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(
      create_dataset("data", "INT", c(2, 3), max_dims = c(Inf, 5)),
      "data"
    )
    expect_invisible(alter_dimension("data", c(4, 5)))
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(4, 5))
    )
  })
})

test_that("create_dataset() accepts explicit chunk sizes and compression", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_identical(
      create_dataset(
        "data",
        "DOUBLE",
        c(8, 6),
        chunks = c(4, 3),
        compression = "zlib"
      ),
      "data"
    )
    expect_identical(
      get_dimension("data", "DATASET"),
      bit64::as.integer64(c(8, 6))
    )
  })
})

test_that("create_dataset() rejects incompatible storage specifications", {
  expect_error(
    create_dataset("data", "INT", c(2, 3), max_dims = NULL),
    "max_dims"
  )
  expect_error(
    create_dataset("data", "INT", c(2, 3), max_dims = 10),
    "max_dims"
  )
  expect_error(
    create_dataset("data", "INT", c(2, 3), max_dims = c(1, 3)),
    "max_dims"
  )
  expect_error(
    create_dataset(
      "data",
      "INT",
      2,
      max_dims = Inf,
      layout = "contiguous"
    ),
    "chunked"
  )
  expect_error(
    create_dataset(
      "data",
      "INT",
      2,
      compression = "zlib",
      layout = "compact"
    ),
    "chunked"
  )
  expect_error(
    create_dataset("data", "INT", c(2, 3), chunks = c(2, 0)),
    "chunks"
  )
  expect_error(
    create_dataset("data", "INT", c(2, 3), chunks = 2),
    "chunks"
  )
  expect_error(create_dataset("data", "INT", chunks = 2), "chunks")
  expect_error(
    create_dataset("data", "INT", max_dims = Inf),
    "max_dims"
  )
  expect_error(create_dataset("data", "INT", 2, layout = "invalid"))
  expect_error(create_dataset(
    "data",
    "INT",
    2,
    compression = "invalid"
  ))
})


test_that("create_dataset() and create_attribute() support enumerations", {
  skip(
    "Enumeration type creation is not yet supported by the R interface"
  )
})


test_that("create_dataset() and create_attribute() support compound types", {
  skip("Compound type creation is not yet supported by the R interface")
})
