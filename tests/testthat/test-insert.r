skip_if_no_hql()

# INT, DOUBLE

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


test_that("set_data round-trips a numeric matrix with transposition", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "matrix_int" AS INT(2, 3)')
    x <- matrix(1:6, nrow = 2L, ncol = 3L)
    expect_invisible(set_data(x, "matrix_int", "DATASET"))
    expect_identical(get_data("matrix_int", "DATASET"), x)
  })
})


test_that("set_data() writes only the selected slab", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = 8L)
    set_data(integer(8L), "data", "DATASET")
    expect_invisible(set_data(
      c(7L, 8L, 9L),
      "data",
      "DATASET",
      selection = slab(1L, stride = 2L, count = 3L)
    ))
    expect_identical(
      get_data("data", "DATASET"),
      c(0L, 7L, 0L, 8L, 0L, 9L, 0L, 0L)
    )
  })
})

test_that("set_data() validates selected element count", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    create_dataset("data", "INT", dims = 8L)
    expect_error(
      set_data(
        1:2,
        "data",
        "DATASET",
        selection = slab(1L, count = 3L)
      ),
      "Input length does not match"
    )
    expect_error(
      get_data("data", "DATASET", selection = slab(7L, count = 3L)),
      "exceeds object dimensions"
    )
  })
})


# CHAR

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

    expect_invisible(set_data("ABC", "letters", "ATTRIBUTE"))
    expect_identical(get_data("letters", "ATTRIBUTE"), "ABC")

    expect_invisible(set_data("AB", "letters", "ATTRIBUTE"))
    expect_identical(get_data("letters", "ATTRIBUTE"), "AB")

    expect_invisible(set_data("A", "letters", "ATTRIBUTE"))
    expect_identical(get_data("letters", "ATTRIBUTE"), "A")

    expect_invisible(set_data("", "letters", "ATTRIBUTE"))
    expect_identical(get_data("letters", "ATTRIBUTE"), "")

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


# VARCHAR

test_that("set_data writes VARCHAR datasets and attributes through memory", {
  skip("VARCHAR memory operations are unsupported in HDFql 2.6.0.")

  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "one" AS VARCHAR')
    execute_hql('CREATE ATTRIBUTE "many" AS VARCHAR')
    execute_hql('CREATE ATTRIBUTE "quoted" AS VARCHAR')

    expect_invisible(set_data("A", "one", "ATTRIBUTE"))
    expect_invisible(set_data("ABc", "many", "ATTRIBUTE"))
    expect_invisible(set_data('"B"', "quoted", "ATTRIBUTE"))

    expect_identical(get_data("one", "ATTRIBUTE"), "A")
    expect_identical(get_data("many", "ATTRIBUTE"), "ABc")
    expect_identical(get_data("quoted", "ATTRIBUTE"), '"B"')
  })
})


# ENUMERATION

test_that("set_data() writes integer values to enumeration datasets", {
  skip(
    "Enumeration and compound type creation is not yet supported by the R interface."
  )
  tf <- tempfile(fileext = ".h5")

  with_hql_file(tf, {
    execute_hql(
      paste0(
        'CREATE DATASET "status" AS ',
        'INT ENUMERATION(pending AS 0, running AS 10, complete AS 20)(3)'
      )
    )

    values <- c(0L, 20L, 10L)

    expect_invisible(
      set_data(values, "status", "DATASET")
    )

    expect_identical(
      get_data_type("status", "DATASET"),
      "HDFQL_ENUMERATION"
    )
  })
})
