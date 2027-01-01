test_that("import_data() imports integer values from text", {
  tf <- tempfile(fileext = ".h5")
  input <- tempfile(fileext = ".txt")
  withr::defer(unlink(input))
  writeLines("1,2,3", input)
  with_hql_file(tf, {
    create_dataset("numbers", "INT", dims = 3L)
    expect_identical(
      import_data("numbers", input, "DATASET"),
      "numbers"
    )
    expect_identical(get_data("numbers", "DATASET"), 1:3)
  })
})


test_that("import_data() imports integer attributes from text", {
  tf <- tempfile(fileext = ".h5")
  input <- tempfile(fileext = ".txt")
  withr::defer(unlink(input))
  writeLines("4,5", input)
  with_hql_file(tf, {
    create_attribute("scores", "INT", dims = 2L)
    expect_identical(
      import_data("scores", input, "ATTRIBUTE"),
      "scores"
    )
    expect_identical(get_data("scores", "ATTRIBUTE"), c(4L, 5L))
  })
})


test_that("import_data() imports binary integers", {
  tf <- tempfile(fileext = ".h5")
  input <- tempfile(fileext = ".bin")
  withr::defer(unlink(input))
  values <- c(10L, 20L, 30L, 40L)
  writeBin(values, input, size = 4L)
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = 4L)
    expect_identical(
      import_data("data", input, format = "binary"),
      "data"
    )
    expect_identical(get_data("data", "DATASET"), values)
  })
})


test_that("import_data() reads binary data exported by HDFql", {
  tf <- tempfile(fileext = ".h5")
  output <- tempfile(fileext = ".bin")
  withr::defer(unlink(output))
  with_hql_file(tf, {
    create_dataset("original", "DOUBLE", dims = 3L)
    create_dataset("restored", "DOUBLE", dims = 3L)
    values <- c(1.25, 2.5, 3.75)
    set_data(values, "original", "DATASET")
    export_data("original", output, format = "binary", truncate = TRUE)
    import_data("restored", output, format = "binary")
    expect_identical(get_data("restored", "DATASET"), values)
  })
})


test_that("import_data() validates format-specific arguments", {
  expect_error(import_data("", "file.txt"))
  expect_error(import_data("data", ""))
  expect_error(import_data("data", "file.txt", format = "invalid"))
  expect_error(import_data("data", "file.txt", skip = -1))
  expect_error(
    import_data("data", "file.bin", format = "binary", separator = ","),
    "Unsupported binary import option"
  )
  expect_error(
    import_data("data", "file.txt", sheet = "Sheet1"),
    "Unsupported text import option"
  )
  expect_error(
    import_data("data", "file.txt", unknown = 1),
    "Unsupported text import option"
  )
})


test_that("import_data() supports Excel files", {
  skip("Excel support requires the optional HDFql libxl dependency")
})
