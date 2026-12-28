skip_if_no_hql()

test_that("set_data writes fixed-width CHAR attributes through memory", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "one" AS CHAR(1)')
    execute_hql('CREATE ATTRIBUTE "many" AS CHAR(3)')
    execute_hql('CREATE ATTRIBUTE "quoted" AS CHAR(3)')

    expect_invisible(set_data("A", "one", "ATTRIBUTE"))
    expect_invisible(set_data("ABc", "many", "ATTRIBUTE"))
    expect_invisible(set_data('"B"', "quoted", "ATTRIBUTE"))

    expect_identical(get_data("one", "ATTRIBUTE"), "A")
    expect_identical(get_data("many", "ATTRIBUTE"), "ABc")
    expect_identical(get_data("quoted", "ATTRIBUTE"), '"B"')
  })
})

test_that("set_data writes fixed-width CHAR datasets through memory", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "one" AS CHAR(1)')
    execute_hql('CREATE DATASET "many" AS CHAR(3)')

    expect_invisible(set_data("A", "one", "DATASET"))
    expect_invisible(set_data("ABc", "many", "DATASET"))

    expect_identical(get_data("one", "DATASET"), "A")
    expect_identical(get_data("many", "DATASET"), "ABc")
  })
})

test_that("set_data pads shorter CHAR strings and rejects invalid input", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "letters" AS CHAR(3)')

    for (value in c("ABC", "AB", "A", "")) {
      expect_invisible(set_data(value, "letters", "ATTRIBUTE"))
      expect_identical(get_data("letters", "ATTRIBUTE"), value)
    }

    expect_error(
      set_data("ABCD", "letters", "ATTRIBUTE"),
      "String byte length exceeds the fixed CHAR width"
    )
    expect_error(
      set_data(c("A", "B", "C"), "letters", "ATTRIBUTE"),
      "one nonmissing string per HDFql element"
    )
    expect_error(
      set_data(NA_character_, "letters", "ATTRIBUTE"),
      "one nonmissing string per HDFql element"
    )
    expect_error(
      set_data(1:3, "letters", "ATTRIBUTE"),
      "one nonmissing string per HDFql element"
    )
  })
})

test_that("set_data writes INT and DOUBLE datasets through memory", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "ints" AS INT(3)')
    execute_hql('CREATE DATASET "doubles" AS DOUBLE(3)')

    expect_invisible(set_data(c(2L, 3L, 5L), "ints", "DATASET"))
    expect_invisible(set_data(
      c(1.25, -2.5, 3.75),
      "doubles",
      "DATASET"
    ))

    expect_identical(get_data("ints", "DATASET"), c(2L, 3L, 5L))
    expect_equal(get_data("doubles", "DATASET"), c(1.25, -2.5, 3.75))
  })
})

test_that("set_data rejects incorrect numeric types and lengths", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "ints" AS INT(3)')

    expect_error(
      set_data(c(1, 2, 3), "ints", "DATASET"),
      "does not match"
    )
    expect_error(
      set_data(c(1L, 2L), "ints", "DATASET"),
      "Input length does not match"
    )
  })
})

test_that("set_data rejects VARCHAR before native memory registration", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "strings" AS VARCHAR(3)')

    expect_error(
      set_data(c("a", "bb", "ccc"), "strings", "DATASET"),
      "VARCHAR memory writes are unsupported"
    )
  })
})

test_that("set_data round-trips a numeric matrix with transposition", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "matrix_int" AS INT(2, 3)')
    x <- matrix(1:6, nrow = 2L, ncol = 3L)
    expect_invisible(set_data(x, "matrix_int", "DATASET"))
    expect_identical(get_data("matrix_int", "DATASET"), x)
  })
})

test_that("set_data round-trips multidimensional fixed-width CHAR", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    # CHAR(3, 2, 2) is intended to represent four three-byte strings.
    # This declaration is an API compatibility assumption to validate.
    execute_hql('CREATE DATASET "matrix_char" AS CHAR(2, 2, 3)')
    x <- matrix(c("A", "BC", "DEF", ""), nrow = 2L, ncol = 2L)
    expect_invisible(set_data(x, "matrix_char", "DATASET"))
    expect_identical(
      get_data("matrix_char", "DATASET"),
      x
    )
  })
})

test_that("set_data rejects oversized elements in multidimensional CHAR", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "matrix_char" AS CHAR(2, 2, 3)')
    x <- matrix(c("A", "BC", "TOO-LONG", "D"), nrow = 2L)
    expect_error(
      set_data(x, "matrix_char", "DATASET"),
      "String byte length exceeds the fixed CHAR width"
    )
  })
})


test_that("set_data round-trips a two-dimensional CHAR array", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "chars" AS CHAR(3, 2, 2)')

    expect_identical(
      get_dimension("chars", "DATASET"),
      bit64::as.integer64(c(3, 2))
    )
    expect_identical(
      get_size("chars", "DATASET"),
      bit64::as.integer64(12)
    )

    x <- matrix(c("A", "BC", "", "D", "EF", "G"), nrow = 3L, ncol = 2L)
    expect_invisible(set_data(x, "chars", "DATASET"))
    expect_identical(get_data("chars", "DATASET"), x)
  })
})

test_that("set_data rejects an oversized element in a CHAR matrix", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "chars" AS CHAR(3, 2, 2)')
    x <- matrix(c("A", "BC", "XYZ", "D", "EF", "G"), nrow = 3L)
    expect_error(
      set_data(x, "chars", "DATASET"),
      "String byte length exceeds the fixed CHAR width"
    )
  })
})

test_that("set_data rejects incorrect CHAR matrix shape", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "chars" AS CHAR(3, 2, 2)')
    x <- matrix(c("A", "B", "C", "D", "E", "F"), nrow = 2L, ncol = 3L)
    expect_error(
      set_data(x, "chars", "DATASET"),
      "Input array dimensions do not match"
    )
  })
})

test_that("CHAR matrix supports transpose FALSE consistently", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "chars" AS CHAR(3, 2, 2)')
    # Native-order input has the reverse dimensions of the HDFql shape.
    x <- matrix(c("A", "BC", "D", "EF", "G", "H"), nrow = 2L, ncol = 3L)
    expect_invisible(set_data(x, "chars", "DATASET", transpose = FALSE))
    expect_identical(get_data("chars", "DATASET", transpose = FALSE), x)
  })
})
