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
