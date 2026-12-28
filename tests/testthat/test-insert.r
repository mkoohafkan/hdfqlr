skip_if_no_hql()

test_that("set_data writes fixed-width CHAR attributes through memory", {
  #  skip("CHAR")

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

test_that("set_data checks CHAR byte width and input type", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE ATTRIBUTE "letters" AS CHAR(3)')
    expect_error(set_data("AB", "letters", "ATTRIBUTE"), "byte length")
    expect_error(
      set_data("ABCD", "letters", "ATTRIBUTE"),
      "byte length"
    )
    expect_error(
      set_data(c("A", "B", "C"), "letters", "ATTRIBUTE"),
      "one nonmissing"
    )
    expect_error(
      set_data(NA_character_, "letters", "ATTRIBUTE"),
      "one nonmissing"
    )
    expect_error(
      set_data(1:3, "letters", "ATTRIBUTE"),
      "one nonmissing"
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
    expect_error(set_data(c(1L, 2L), "ints", "DATASET"), "Input length")
  })
})


test_that("set_data refuses VARCHAR memory writes before registration", {
  tf <- tempfile(fileext = ".h5")
  with_hql_file(tf, {
    execute_hql('CREATE DATASET "strings" AS VARCHAR(3)')
    expect_error(
      set_data(c("a", "bb", "ccc"), "strings", "DATASET"),
      "VARCHAR memory writes are unsupported"
    )
  })
})
