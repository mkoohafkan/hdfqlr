test_that("import_data() imports integer values from a text file", {
  tf <- tempfile(fileext = ".h5")
  input <- tempfile(fileext = ".txt")
  withr::defer(unlink(input))
  writeLines("1,2,3", input)
  with_hql_file(tf, {
    create_dataset("numbers", "INT", dims = 3L)
    expect_identical(import_data("numbers", input, "DATASET"), "numbers")
    expect_identical(get_data("numbers", "DATASET"), 1:3)
  })
})

test_that("import_data() imports text values into an attribute", {
  tf <- tempfile(fileext = ".h5")
  input <- tempfile(fileext = ".txt")
  withr::defer(unlink(input))
  writeLines("4,5", input)
  with_hql_file(tf, {
    create_attribute("scores", "INT", dims = 2L)
    expect_identical(import_data("scores", input, "ATTRIBUTE"), "scores")
    expect_identical(get_data("scores", "ATTRIBUTE"), c(4L, 5L))
  })
})

test_that("import_data() validates arguments", {
  expect_error(import_data("", "file.txt"))
  expect_error(import_data("data", ""))
  expect_error(import_data("data", "file.txt", format = "invalid"))
  expect_error(import_data("data", "file.txt", skip = -1))
  expect_error(import_data("data", "file.txt", sheet = "Sheet1"))
})
