test_that("export_data() exports integer data to a text file", {
  tf <- tempfile(fileext = ".h5")
  output <- tempfile(fileext = ".txt")
  withr::defer(unlink(output))
  with_hql_file(tf, {
    create_dataset("numbers", "INT", dims = 3L)
    set_data(1:3, "numbers", "DATASET")
    expect_identical(export_data("numbers", output, "DATASET", truncate = TRUE),
                     output)
    expect_identical(readLines(output, warn = FALSE), "1,2,3")
  })
})

test_that("export_data() overwrites an existing text file when requested", {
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

test_that("export_data() validates arguments", {
  expect_error(export_data("", "out.txt"))
  expect_error(export_data("data", ""))
  expect_error(export_data("data", "out.txt", truncate = NA))
  expect_error(export_data("data", "out.txt", format = "invalid"))
  expect_error(export_data("data", "out.txt", split = -1))
})
