skip_if_no_hql()

test_that("file creation and closing work", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(hql_close_file(), silent = TRUE), priority = "first")

  expect_identical(hql_create_file(tf), tf)
  expect_true(file.exists(tf))
  expect_null(hql_flush_file())
  expect_null(hql_close_file())
})


test_that("files can be created without opening and subsequently used", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(hql_close_file(), silent = TRUE), priority = "first")

  expect_identical(
    hql_create_file(tf, use = FALSE),
    tf
  )
  expect_true(file.exists(tf))
  expect_identical(
    hql_use_file(tf),
    tf
  )
  expect_null(hql_close_file())
})


test_that("read-only access prevents modification", {
  tf <- tempfile(fileext = ".h5")
  withr::defer(unlink(tf), priority = "last")
  withr::defer(try(hql_close_file(), silent = TRUE), priority = "first")

  hql_create_file(tf)
  hql_close_file()
  expect_identical(
    hql_use_file(tf, readonly = TRUE),
    tf
  )
  script <- 'CREATE GROUP "should_not_exist"'
  expect_error(execute_hql(script))
  expect_null(hql_close_file())
})


test_that("invalid file paths and options are rejected", {
  expect_error(hql_create_file(character()))
  expect_error(hql_use_file(NA_character_))
  expect_error(hql_create_file("", use = TRUE))
  expect_error(hql_create_file("x.h5", use = NA))
  expect_error(hql_use_file("x.h5", readonly = NA))
  expect_error(hql_close_file(all = NA))
})
