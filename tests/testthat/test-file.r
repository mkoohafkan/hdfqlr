skip_if_no_hql()

test_that("file creation and closing work", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(close_file(), silent = TRUE), priority = "first")

  expect_identical(create_file(tf), tf)
  expect_true(file.exists(tf))
  expect_null(flush_file())
  expect_null(close_file())
})


test_that("files can be created without opening and subsequently used", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(close_file(), silent = TRUE), priority = "first")

  expect_identical(
    create_file(tf, use = FALSE),
    tf
  )
  expect_true(file.exists(tf))
  expect_identical(
    use_file(tf),
    tf
  )
  expect_null(close_file())
})


test_that("create_file with truncate replaces existing HDF5 contents", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf))

  create_file(tf, use = TRUE)
  withr::defer(close_file(path = tf))

  execute_hql('CREATE DATASET "old" AS INT')

  close_file(path = tf)

  # Recreate and reopen the file, deleting its previous contents
  expect_invisible(
    create_file(tf, use = TRUE, truncate = TRUE)
  )

  # The original dataset should no longer exist
  expect_error(
    get_data_type("old", "DATASET")
  )

  # The recreated file should accept new datasets
  execute_hql('CREATE DATASET "new" AS INT')

  expect_identical(
    get_data_type("new", "DATASET"),
    "HDFQL_INT"
  )
})


test_that("read-only access prevents modification", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(close_file(), silent = TRUE), priority = "first")

  create_file(tf)
  close_file()
  expect_identical(
    use_file(tf, readonly = TRUE),
    tf
  )
  script <- 'CREATE GROUP "should_not_exist"'
  expect_error(execute_hql(script))
  expect_null(close_file())
})


test_that("invalid file paths and options are rejected", {
  expect_error(create_file(character()))
  expect_error(use_file(NA_character_))
  expect_error(create_file("", use = TRUE))
  expect_error(create_file("x.h5", use = NA))
  expect_error(use_file("x.h5", readonly = NA))
  expect_error(close_file(all = NA))
})


test_that("drop_file removes an existing HDF5 file", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf))

  execute_hql(sprintf('CREATE FILE "%s"', tf))
  expect_true(file.exists(tf))
  expect_invisible(drop_file(tf))
  expect_false(file.exists(tf))
})


test_that("rename_file() renames a closed HDF5 file", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))
  create_file(source, use = TRUE)
  create_dataset("contents", "INT")
  close_file(path = source)
  expect_identical(rename_file(source, destination), destination)
  expect_false(file.exists(source))
  expect_true(file.exists(destination))
  use_file(destination)
  withr::defer(close_file(path = destination))
  expect_identical(get_data_type("contents", "DATASET"), "HDFQL_INT")
})


test_that("rename_file() rejects existing destinations unless truncating", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))
  create_file(source, use = FALSE)
  create_file(destination, use = FALSE)
  expect_error(rename_file(source, destination))
  expect_identical(
    rename_file(source, destination, truncate = TRUE),
    destination
  )
  expect_false(file.exists(source))
  expect_true(file.exists(destination))
})


test_that("rename_file() validates arguments", {
  expect_error(rename_file("", "new.h5"))
  expect_error(rename_file("old.h5", ""))
  expect_error(rename_file("old.h5", "new.h5", truncate = 1))
})


test_that("copy_file() copies an existing HDF5 file", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))

  # Create and close the source file
  create_file(source, use = TRUE)
  execute_hql('CREATE DATASET "original" AS INT')
  close_file(path = source)

  # Copy the closed file
  expect_identical(
    copy_file(source, destination),
    destination
  )

  # Verify that the destination contains the original dataset
  use_file(destination)
  withr::defer(close_file(path = destination))

  expect_identical(
    get_data_type("original", "DATASET"),
    "HDFQL_INT"
  )
})


test_that("copy_file() rejects an existing destination", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))

  create_file(source, use = FALSE)
  create_file(destination, use = FALSE)

  expect_error(
    copy_file(source, destination)
  )
})


test_that("copy_file() truncates an existing destination", {
  source <- tempfile(fileext = ".h5")
  destination <- tempfile(fileext = ".h5")
  withr::defer(unlink(c(source, destination)))

  # Create the source
  create_file(source, use = TRUE)
  execute_hql('CREATE DATASET "source_data" AS INT')
  close_file(path = source)

  # Create the destination with different contents
  create_file(destination, use = TRUE)
  execute_hql('CREATE DATASET "old_data" AS DOUBLE')
  close_file(path = destination)

  # Replace the destination
  expect_identical(
    copy_file(source, destination, truncate = TRUE),
    destination
  )

  # Verify the copied contents
  use_file(destination)
  withr::defer(close_file(path = destination))

  expect_identical(
    get_data_type("source_data", "DATASET"),
    "HDFQL_INT"
  )

  expect_error(
    get_data_type("old_data", "DATASET")
  )
})


test_that("copy_file() validates arguments", {
  expect_error(copy_file("", "destination.h5"))
  expect_error(copy_file(NA_character_, "destination.h5"))
  expect_error(copy_file("source.h5", ""))
  expect_error(copy_file("source.h5", NA_character_))
  expect_error(copy_file("source.h5", "destination.h5", truncate = NA))
  expect_error(copy_file("source.h5", "destination.h5", truncate = 1))
})
