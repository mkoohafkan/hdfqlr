test_that("Missing HDFql connection detected", {
  fake_store <- .hql_store()
  local_mocked_bindings(
    .store = fake_store,
    .package = "hdfqlr"
  )

  expect_false(hql_is_loaded())
  expect_error(hql_connection(), "HDFql is not loaded")
  expect_error(hql_connection("wrapper"), "HDFql is not loaded")
  expect_error(stop_not_loaded(), "HDFql is not loaded")
})


test_that("Defined HDFql connection detected", {
  fake_store <- .hql_store()
  fake_store$set(list(
    loaded = TRUE,
    wrapper = new.env(),
    path = "some/dir/hdfqlr/lib",
    libraries = c("foo.dll", "bar.dll"),
    dlls = list()
  ))

  local_mocked_bindings(
    .store = fake_store,
    .package = "hdfqlr"
  )

  expect_true(hql_is_loaded())
  expect_type(hql_connection(), "list")
  expect_type(hql_connection("wrapper"), "environment")
  expect_type(hql_connection("dlls"), "list")
  expect_error(
    hql_connection(c("loaded", "wrapper")),
    "'arg' must be of length 1"
  )
  expect_identical(
    hql_connection("path"),
    "some/dir/hdfqlr/lib"
  )
  expect_identical(
    hql_connection("libraries"),
    c("foo.dll", "bar.dll")
  )
})
