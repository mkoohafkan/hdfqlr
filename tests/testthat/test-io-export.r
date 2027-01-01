test_that("export_data() exports integer data to text", {
  tf <- tempfile(fileext = ".h5")
  output <- tempfile(fileext = ".txt")
  withr::defer(unlink(output))
  with_hql_file(tf, {
    create_dataset("numbers", "INT", dims = 3L)
    set_data(1:3, "numbers", "DATASET")
    expect_identical(
      export_data("numbers", output, "DATASET", truncate = TRUE),
      output
    )
    expect_identical(readLines(output, warn = FALSE), "1,2,3")
  })
})

test_that("export_data() truncates existing text output", {
  tf <- tempfile(fileext = ".h5")
  output <- tempfile(fileext = ".txt")
  withr::defer(unlink(output))
  writeLines("old content", output)
  with_hql_file(tf, {
    create_dataset("numbers", "INT", dims = 2L)
    set_data(c(7L, 8L), "numbers", "DATASET")
    export_data("numbers", output, "DATASET", truncate = TRUE)
    expect_identical(readLines(output, warn = FALSE), "7,8")
  })
})

test_that("export_data() writes binary integers", {
  tf <- tempfile(fileext = ".h5")
  output <- tempfile(fileext = ".bin")
  withr::defer(unlink(output))
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = 4L)
    values <- c(10L, 20L, 30L, 40L)
    set_data(values, "data", "DATASET")
    expect_identical(
      export_data("data", output, format = "binary", truncate = TRUE),
      output
    )
    expect_identical(
      readBin(output, integer(), n = 4L, size = 4L),
      values
    )
  })
})


test_that("export_data() validates format-specific arguments", {
  expect_error(export_data("", "out.txt"))
  expect_error(export_data("data", ""))
  expect_error(export_data("data", "out.txt", truncate = NA))
  expect_error(export_data("data", "out.txt", format = "invalid"))
  expect_error(export_data("data", "out.txt", split = -1))
  expect_error(
    export_data("data", "out.bin", format = "binary", split = 2),
    "Unsupported binary export option"
  )
  expect_error(
    export_data("data", "out.txt", sheet = "Sheet1"),
    "Unsupported text export option"
  )
  expect_error(
    export_data("data", "out.txt", unknown = 1),
    "Unsupported text export option"
  )
})


test_that("export_data() supports Excel files", {
  skip("Excel support requires the optional HDFql libxl dependency")
})
