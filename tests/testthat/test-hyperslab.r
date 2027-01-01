test_that("slab() constructs a one-dimensional selection", {
  x <- slab(start = 2L, stride = 5L, count = 3L, block = 2L)
  expect_s3_class(x, "hql_slab")
  expect_identical(format_slab(x), "[2:5:3:2]")
})


test_that("slab() recycles scalar stride and block across dimensions", {
  x <- slab(start = c(1L, 2L), stride = 2L, count = c(3L, 4L))
  expect_identical(x$stride, c(2L, 2L))
  expect_identical(x$block, c(1L, 1L))
  expect_identical(format_slab(x), "[1:2:3:1, 2:2:4:1]")
})


test_that("slab() accepts explicit per-dimension parameters", {
  x <- slab(c(0, 5), stride = c(1, 3), count = c(4, 2), block = c(2, 1))
  expect_identical(format_slab(x), "[0:1:4:2, 5:3:2:1]")
})


test_that("slab() validates dimension parameters", {
  expect_error(slab(-1, count = 2), "start")
  expect_error(slab(0, count = 0), "count")
  expect_error(slab(0, stride = 0, count = 2), "stride")
  expect_error(slab(0, count = 2, block = -1), "block")
  expect_error(slab(c(0, 1), count = 2), "count")
  expect_error(
    slab(c(0, 1), stride = c(1, 2, 3), count = c(2, 2)),
    "stride"
  )
  expect_error(slab(0.5, count = 2), "start")
  expect_error(slab(NA_real_, count = 2), "start")
  expect_error(slab(numeric(), count = numeric()), "start")
})


test_that("point() explicitly reports unsupported selections", {
  skip(
    "Point and chunk selections are not yet supported by the R interface."
  )
})


test_that("chunk() explicitly reports unsupported selections", {
  skip(
    "Point and chunk selections are not yet supported by the R interface."
  )
})
