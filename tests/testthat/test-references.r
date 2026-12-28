skip_if_no_hql()

test_that("explicit constant lookup uses the loaded wrapper", {
  hql <- hql_connection("wrapper")

  expect_named(
    hql_constants(c("HDFQL_SUCCESS", "HDFQL_INT")),
    c("HDFQL_SUCCESS", "HDFQL_INT")
  )
  expect_identical(
    hql_constants("HDFQL_SUCCESS"),
    list(HDFQL_SUCCESS = hql$HDFQL_SUCCESS)
  )
  expect_identical(
    hql_constants("HDFQL_INT"),
    list("HDFQL_INT" = hql$HDFQL_INT)
  )
  expect_error(
    hql_constants("HDFQL_NOT_A_CONSTANT"),
    "Missing HDFql constants"
  )
  expect_error(
    hql_constants(c("HDFQL_INT", "HDFQL_INT")),
    "unique"
  )
  expect_error(
    hql_constants(NA),
    "nonmissing"
  )
})


test_that("reference lookup handles both directions and failures", {
  mapping <- list(ONE = 1L, TWO = 2L)

  expect_identical(
    get_key("ONE", mapping),
    1L
  )
  expect_identical(
    get_key(2L, mapping, TRUE),
    "TWO"
  )
  expect_null(get_key("MISSING", mapping))
  expect_null(get_key(3L, mapping, TRUE))
  expect_error(get_key("ONE", list()), "empty")
  expect_error(get_key(character(), mapping), "one nonmissing")
  expect_error(get_key(NA, mapping), "one nonmissing")
  expect_error(get_key(1L, list(A = 1L, B = 1L), TRUE), "Ambiguous")
})


test_that("object, data type, and charset mappings resolve vendor constants", {
  hql <- hql_connection("wrapper")
  mappings <- list(
    hql_object_types(),
    hql_data_types(),
    hql_charsets()
  )

  expect_type(hql_object_types(), "list")
  expect_type(hql_data_types(), "list")
  expect_type(hql_charsets(), "list")

  expect_named(hql_object_types())
  expect_named(hql_data_types())
  expect_named(hql_charsets())

  expect_all_false(duplicated(names(hql_object_types())))
  expect_all_false(duplicated(names(hql_data_types())))
  expect_all_false(duplicated(names(hql_charsets())))

  expect_in(names(hql_object_types()), ls(hql))
  expect_in(names(hql_data_types()), ls(hql))
  expect_in(names(hql_charsets()), ls(hql))

  expect_contains(
    names(hql_object_types()),
    c("HDFQL_GROUP", "HDFQL_DATASET", "HDFQL_ATTRIBUTE")
  )

  expect_contains(
    names(hql_data_types()),
    c("HDFQL_INT", "HDFQL_DOUBLE", "HDFQL_CHAR")
  )
})


test_that("error references include the native success and error codes", {
  hql <- hql_connection("wrapper")
  errors <- hql_error_types()
  expected <- grep(
    "^HDFQL_ERROR_",
    ls(hql, all.names = TRUE),
    value = TRUE
  )

  expect_in("HDFQL_SUCCESS", names(errors))
  expect_setequal(names(errors), c("HDFQL_SUCCESS", expected))
  expect_identical(errors[["HDFQL_SUCCESS"]], hql$HDFQL_SUCCESS)

  # test that values are extracted without modification
  error_vals <- stats::setNames(
    lapply(
      names(errors),
      function(name) get(name, envir = hql, inherits = FALSE)
    ),
    names(errors)
  )
  expect_identical(
    errors,
    error_vals
  )
})


test_that("R storage mappings describe the supported representations", {
  types <- hql_Rtypes()

  expect_type(types, "list")
  expect_named(types, names(types), ignore.order = FALSE)
  expect_identical(
    types[["HDFQL_INT"]],
    "integer"
  )
  expect_identical(
    types[["HDFQL_DOUBLE"]],
    "double"
  )
  expect_identical(
    types[["HDFQL_BIGINT"]],
    "integer64"
  )
  expect_identical(
    types[["HDFQL_CHAR"]],
    "character"
  )
  expect_identical(
    types[["HDFQL_VARCHAR"]],
    "character"
  )
  expect_null(get_key("HDFQL_UNDEFINED", types))
  expect_error(get_key("integer", types, TRUE), "Ambiguous")
})


test_that("cursor references resolve to callable vendor functions", {
  hql <- hql_connection("wrapper")
  cursors <- hql_data_cursors()

  expect_type(cursors, "list")
  expect_all_true(
    c("HDFQL_INT", "HDFQL_DOUBLE", "HDFQL_CHAR") %in%
      names(cursors)
  )
  expect_all_true(vapply(cursors, is.function, logical(1)))
  expect_identical(
    cursors[["HDFQL_INT"]],
    hql$hdfql_cursor_get_int
  )
  expect_identical(
    cursors[["HDFQL_DOUBLE"]],
    hql$hdfql_cursor_get_double
  )
})
