skip_if_no_hql()

test_that("explicit constant lookup uses the loaded wrapper", {
  hql <- hql_connection("wrapper")
  values <- hql_constants(c("HDFQL_SUCCESS", "HDFQL_INT"))

  expect_named(values, c("HDFQL_SUCCESS", "HDFQL_INT"))
  expect_identical(values[["HDFQL_SUCCESS"]], hql$HDFQL_SUCCESS)
  expect_identical(values[["HDFQL_INT"]], hql$HDFQL_INT)
  expect_error(hql_constants("HDFQL_NOT_A_CONSTANT"),
               "Missing HDFql constants")
  expect_error(hql_constants(c("HDFQL_INT", "HDFQL_INT")),
               "unique")
  expect_error(hql_constants(NA_character_), "nonmissing")
})


test_that("reference lookup handles both directions and failures", {
  mapping <- list(ONE = 1L, TWO = 2L)

  expect_identical(get_key("ONE", mapping), 1L)
  expect_identical(get_key(2L, mapping, TRUE), "TWO")
  expect_null(get_key("MISSING", mapping))
  expect_null(get_key(3L, mapping, TRUE))
  expect_error(get_key("ONE", list()), "empty")
  expect_error(get_key(character(), mapping), "one nonmissing")
  expect_error(get_key(NA_character_, mapping), "one nonmissing")
  expect_error(get_key(1L, list(A = 1L, B = 1L), TRUE), "Ambiguous")
})


test_that("object, data type, and charset mappings resolve vendor constants", {
  hql <- hql_connection("wrapper")
  mappings <- list(
    hql_object_types(),
    hql_data_types(),
    hql_charsets()
  )

  for (mapping in mappings) {
    expect_type(mapping, "list")
    expect_gt(length(mapping), 0L)
    expect_false(anyDuplicated(names(mapping)) > 0L)
    for (name in names(mapping)) {
      expect_true(exists(name, envir = hql, inherits = FALSE), info = name)
      expect_identical(mapping[[name]], get(name, envir = hql,
                                            inherits = FALSE), info = name)
    }
  }
  expect_true(all(c("HDFQL_GROUP", "HDFQL_DATASET", "HDFQL_ATTRIBUTE") %in%
                    names(hql_object_types())))
  expect_true(all(c("HDFQL_INT", "HDFQL_DOUBLE", "HDFQL_CHAR") %in%
                    names(hql_data_types())))
})


test_that("error references include the native success and error codes", {
  hql <- hql_connection("wrapper")
  errors <- hql_error_types()
  expected <- grep("^HDFQL_ERROR_", ls(hql, all.names = TRUE), value = TRUE)

  expect_true("HDFQL_SUCCESS" %in% names(errors))
  expect_setequal(names(errors), c("HDFQL_SUCCESS", expected))
  expect_identical(errors[["HDFQL_SUCCESS"]], hql$HDFQL_SUCCESS)
  for (name in names(errors)) {
    expect_identical(errors[[name]], get(name, envir = hql,
                                         inherits = FALSE), info = name)
  }
})


test_that("R storage mappings describe the supported representations", {
  types <- hql_Rtypes()

  expect_type(types, "list")
  expect_named(types, names(types), ignore.order = FALSE)
  expect_identical(types[["HDFQL_INT"]], "integer")
  expect_identical(types[["HDFQL_DOUBLE"]], "double")
  expect_identical(types[["HDFQL_BIGINT"]], "integer64")
  expect_identical(types[["HDFQL_CHAR"]], "character")
  expect_identical(types[["HDFQL_VARCHAR"]], "character")
  expect_null(get_key("HDFQL_UNDEFINED", types))
  expect_error(get_key("integer", types, TRUE), "Ambiguous")
})


test_that("cursor references resolve to callable vendor functions", {
  hql <- hql_connection("wrapper")
  cursors <- hql_data_cursors()

  expect_type(cursors, "list")
  expect_true(all(c("HDFQL_INT", "HDFQL_DOUBLE", "HDFQL_CHAR") %in%
                    names(cursors)))
  expect_true(all(vapply(cursors, is.function, logical(1))))
  expect_identical(cursors[["HDFQL_INT"]], hql$hdfql_cursor_get_int)
  expect_identical(cursors[["HDFQL_DOUBLE"]], hql$hdfql_cursor_get_double)
})
