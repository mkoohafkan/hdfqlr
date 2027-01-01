skip_if_no_hql()

test_that("integer dataset reads through registered memory", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "integer_dataset" AS INT(3, 2)')
    execute_hql(
      'INSERT INTO DATASET "integer_dataset" VALUES(1, 2, 3, 4, 5, 6)'
    )

    values <- get_data("integer_dataset", "DATASET")

    expect_type(values, "integer")
    expect_shape(values, dim = c(3L, 2L))
    expect_identical(
      values,
      matrix(1:6, nrow = 3, byrow = TRUE)
    )
  })
})


test_that("transpose option changes array orientation", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "integer_dataset" AS INT(3, 2)')
    execute_hql(
      'INSERT INTO DATASET "integer_dataset" VALUES(1, 2, 3, 4, 5, 6)'
    )

    native <- get_data("integer_dataset", transpose = FALSE)
    ordered <- get_data("integer_dataset", transpose = TRUE)

    expect_shape(native, dim = c(2L, 3L))
    expect_shape(ordered, dim = c(3L, 2L))
    expect_identical(aperm(native), ordered)
  })
})


test_that("scalar float attribute can be read", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "float_attribute" AS FLOAT')
    execute_hql(
      'INSERT INTO ATTRIBUTE "float_attribute" VALUES(12.4)'
    )

    value <- get_data("float_attribute", "ATTRIBUTE")

    expect_type(value, "double")
    expect_equal(value, 12.4, tolerance = 1e-5)
  })
})


test_that("get_data errors when the dataset does not exist", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    expect_error(get_data("not_present", "DATASET"))
  })
})


test_that("get_data() reads a one-dimensional slab", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = 12L)
    set_data(1:12, "data", "DATASET")
    expect_identical(
      get_data(
        "data",
        "DATASET",
        selection = slab(1L, stride = 3L, count = 3L)
      ),
      c(2L, 5L, 8L)
    )
  })
})


test_that("get_data() preserves slab array shape", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = c(4L, 5L))
    values <- matrix(seq_len(20L), nrow = 4L)
    set_data(values, "data", "DATASET")
    actual <- get_data(
      "data",
      "DATASET",
      selection = slab(c(1L, 0L), count = c(2L, 3L))
    )
    expect_identical(actual, values[2:3, 1:3, drop = FALSE])
  })
})


# CHAR

test_that("fixed-width CHAR datasets can be read as scalars, vectors, and matrices", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "char_scalar" AS CHAR(5)')
    execute_hql('INSERT INTO DATASET "char_scalar" VALUES("hello")')
    execute_hql('CREATE DATASET "char_vector" AS CHAR(3, 2)')
    execute_hql(paste(
      'INSERT INTO DATASET "char_vector"',
      'VALUES("aa", "bb", "cc")'
    ))
    execute_hql('CREATE DATASET "char_matrix" AS CHAR(3, 2, 2)')
    execute_hql(paste(
      'INSERT INTO DATASET "char_matrix"',
      'VALUES("aa", "bb", "cc", "dd", "ee", "ff")'
    ))

    expect_identical(
      get_data("char_scalar", "DATASET"),
      "hello"
    )
    expect_identical(
      get_data("char_vector", "DATASET"),
      c("aa", "bb", "cc")
    )
    expect_identical(
      get_data("char_matrix", "DATASET"),
      matrix(
        c("aa", "bb", "cc", "dd", "ee", "ff"),
        nrow = 3,
        byrow = TRUE
      )
    )
  })
})


test_that("get_data reads short fixed-width CHAR values from attributes and datasets", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "char_attribute" AS CHAR(5)')
    execute_hql(
      'INSERT INTO ATTRIBUTE "char_attribute" VALUES("A")'
    )

    execute_hql('CREATE DATASET "char_dataset" AS CHAR(5)')
    execute_hql(
      'INSERT INTO DATASET "char_dataset" VALUES("ABc")'
    )

    expect_identical(
      get_data("char_attribute", "ATTRIBUTE"),
      "A"
    )
    expect_identical(
      get_data("char_dataset", "DATASET"),
      "ABc"
    )
  })
})

# VARCHAR

test_that("VARCHAR dataset values can be read through the cursor", {
  skip("VARCHAR memory operations are unsupported in HDFql 2.6.0.")

  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "variable_char" AS VARCHAR(3)')
    execute_hql(
      'INSERT INTO DATASET "variable_char" VALUES("a", "bb", "ccc")'
    )

    expect_identical(
      get_data("variable_char", "DATASET"),
      c("a", "bb", "ccc")
    )
  })
})


# ENUMERATION

test_that("set_data() writes integer values to enumeration attributes", {
  skip(
    "Enumeration memory operations are not yet supported by the R interface."
  )
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    execute_hql(
      paste0(
        'CREATE ATTRIBUTE "quality" AS ',
        'INT ENUMERATION(low AS 2, high AS 7)(2)'
      )
    )

    expect_invisible(
      set_data(c(2L, 7L), "quality", "ATTRIBUTE")
    )
  })
})
