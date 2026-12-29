test_that("hql_wrapper_sections extracts and names sections", {
  file <- write_test_wrapper(list(
    "FIRST SECTION" = "first_marker <- TRUE",
    "SECOND SECTION" = "second_marker <- TRUE"
  ))

  sections <- hql_wrapper_sections(file)

  expect_identical(
    names(sections),
    c("FIRST SECTION", "SECOND SECTION")
  )
  expect_identical(
    grep("first_marker", sections[["FIRST SECTION"]]),
    4L
  )
  expect_identical(
    grep("second_marker", sections[["SECOND SECTION"]]),
    4L
  )
})


test_that("hql_wrapper_sections errors when no section headers are found", {
  file <- tempfile(fileext = ".R")
  writeLines(c("line one", "line two", "line three"), file)

  expect_error(
    hql_wrapper_sections(file),
    "No HDFql wrapper section headers"
  )
})


test_that("hql_wrapper_sections rejects duplicate section titles", {
  file <- write_test_wrapper(list(
    "DUPLICATE" = "first_marker <- TRUE",
    "DUPLICATE" = "second_marker <- TRUE"
  ))

  expect_error(
    hql_wrapper_sections(file),
    "Duplicate HDFql wrapper section titles"
  )
})


test_that("hql_wrapper_source selects required sections in order and includes MPI when present", {
  sections <- list(
    "VARIABLE FUNCTIONS" = "variable",
    "EXTRA SECTION" = "extra",
    "CONSTANTS" = "constants",
    "MPI FUNCTIONS" = "mpi",
    "CURSOR FUNCTIONS" = "cursor",
    "CLASSES" = "classes",
    "GENERAL FUNCTIONS" = "general"
  )

  expect_identical(
    hql_wrapper_source(sections),
    c("constants", "classes", "general", "cursor", "variable", "mpi")
  )
})


test_that("hql_wrapper_source works without the optional MPI section", {
  sections <- list(
    "VARIABLE FUNCTIONS" = "variable",
    "CONSTANTS" = "constants",
    "CURSOR FUNCTIONS" = "cursor",
    "CLASSES" = "classes",
    "GENERAL FUNCTIONS" = "general"
  )

  expect_identical(
    hql_wrapper_source(sections),
    c("constants", "classes", "general", "cursor", "variable")
  )
})


test_that("hql_wrapper_source errors when a required section is missing", {
  sections <- list(
    "CONSTANTS" = "constants",
    "CLASSES" = "classes",
    "GENERAL FUNCTIONS" = "general",
    "VARIABLE FUNCTIONS" = "variable"
  )

  expect_error(
    hql_wrapper_source(sections),
    "Missing HDFql sections: CURSOR FUNCTIONS"
  )
})


test_that(".hql_integer_constants returns the supported version's constants", {
  constants <- .hql_integer_constants("2.6.0")

  expect_type(constants, "character")
  expect_gt(length(constants), 0L)
  expect_all_false(duplicated(constants))
  expect_in(
    c(
      "HDFQL_YES",
      "HDFQL_SUCCESS",
      "HDFQL_DATASET",
      "HDFQL_CHAR",
      "HDFQL_ERROR_UNKNOWN"
    ),
    constants
  )

  expect_error(
    .hql_integer_constants("X.Y.z"),
    "Unrecognized HDFql version"
  )
})


test_that("hql_normalize_constants converts listed constants to integers", {
  wrapper <- make_test_constant_env(value = 1.0)
  wrapper$OTHER_VALUE <- "leave unchanged"

  expect_invisible(hql_normalize_constants(wrapper))

  constants <- .hql_integer_constants("2.6.0")
  normalized <- mget(constants, envir = wrapper, inherits = FALSE)

  expect_all_true(vapply(normalized, is.integer, logical(1)))
  expect_identical(
    wrapper$HDFQL_YES,
    1L
  )
  expect_identical(
    wrapper$HDFQL_VERSION,
    "2.6.0"
  )
  expect_identical(
    wrapper$OTHER_VALUE,
    "leave unchanged"
  )
})


test_that("hql_normalize_constants rejects unsupported versions", {
  wrapper <- make_test_constant_env(version = "9.9.9")

  expect_error(
    hql_normalize_constants(wrapper),
    "Unsupported HDFql wrapper version"
  )
})


test_that("hql_normalize_constants errors when a listed constant is missing", {
  wrapper <- make_test_constant_env()
  rm("HDFQL_YES", envir = wrapper)

  expect_error(
    hql_normalize_constants(wrapper),
    "Missing HDFql 2.6.0 constants: HDFQL_YES"
  )
})


test_that("hql_normalize_constants rejects non-integer or out-of-range values", {
  expect_error(
    hql_normalize_constants(make_test_constant_env(value = "1")),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(make_test_constant_env(value = NA_real_)),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(make_test_constant_env(value = Inf)),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(make_test_constant_env(value = 1.5)),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(
      make_test_constant_env(value = .Machine$integer.max + 1)
    ),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(
      make_test_constant_env(value = -.Machine$integer.max - 1)
    ),
    "Invalid integer value for HDFql constant"
  )
  expect_error(
    hql_normalize_constants(make_test_constant_env(value = c(1, 2))),
    "Invalid integer value for HDFql constant"
  )
})


test_that("initialize_wrapper evaluates definitions and normalizes constants", {
  file <- make_test_init_wrapper_file(include_mpi = TRUE)
  wrapper <- initialize_wrapper(file, "HDFql")

  expect_identical(wrapper$hdfql_shared_library, "HDFql")
  expect_identical(wrapper$HDFQL_VERSION, "2.6.0")
  expect_identical(wrapper$HDFQL_YES, 1L)
  expect_identical(wrapper$wrapper_test_function(), "ok")
  expect_identical(parent.env(wrapper), asNamespace("hdfqlr"))
  expect_type(wrapper$setRefClass, "closure")
})


test_that("initialize_wrapper works without an MPI section", {
  file <- make_test_init_wrapper_file(include_mpi = FALSE)
  wrapper <- initialize_wrapper(file, "HDFql")

  expect_identical(wrapper$wrapper_test_function(), "ok")
})


test_that("initialize_wrapper rejects invalid shared library names", {
  for (shared_library in list(
    "",
    NA_character_,
    c("HDFql", "other"),
    1L
  )) {
    expect_error(
      initialize_wrapper("unused.R", shared_library),
      "Invalid HDFql shared library name"
    )
  }
})
