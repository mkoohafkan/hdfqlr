skip_if_no_hql()

test_that("get_data reads fixed-width CHAR values", {
  skip("CRASHES R")

  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "fixed" AS CHAR(5)'
    execute_hql(script)
    script <- 'INSERT INTO DATASET "fixed" VALUES("hello")'
    execute_hql(script)

    expect_identical(get_data_type("fixed", "DATASET"), "HDFQL_CHAR")

    # crashes if we run get_data("fixed", "DATASET") twice in a row
    expect_identical(get_data("fixed", "DATASET"), "hello")
  })
})

test_that("get_data reads VARCHAR through the cursor", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "variable" AS VARCHAR(3)'
    execute_hql(script)
    script <- 'INSERT INTO DATASET "variable" VALUES("a", "bb", "ccc")'
    execute_hql(script)

    expect_identical(
      get_data_type("variable", "DATASET"),
      "HDFQL_VARCHAR"
    )
    expect_identical(
      as.vector(get_data("variable", "DATASET")),
      c("a", "bb", "ccc")
    )
  })
})

test_that("set_data writes fixed-width CHAR data", {
  skip("CRASHES R")

  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "fixed" AS CHAR(5)'
    execute_hql(script)

    expect_null(set_data("hello", "fixed", "DATASET"))
    # No corresponding R type for HDFql data type hHDFQL_CHAR
    expect_identical(get_data("fixed", "DATASET"), "hello")
  })
})

test_that("set_data writes VARCHAR vectors without memory redirection", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "variable" AS VARCHAR(3)'
    execute_hql(script)

    x <- c("alpha", "beta", "gamma")
    expect_null(set_data(x, "variable", "DATASET"))
    expect_identical(as.vector(get_data("variable", "DATASET")), x)
  })
})

test_that("character type and length mismatches are rejected", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    script <- 'CREATE DATASET "variable" AS VARCHAR(3)'
    execute_hql(script)

    expect_error(set_data(c("a", "b"), "variable", "DATASET"), "length")
    expect_error(
      set_data(c("a", NA_character_, "c"), "variable", "DATASET"),
      "missing"
    )
  })
})

##string_to_array <- function(x) {
##  n <- max(nchar(x))
##  matrix(
##    unlist(strsplit(format(x, with = n), "")),
##    ncol = n,
##    byrow = TRUE
##  )
##}
##

##string_to_array(c("fixed", "five"))
