test_that("automatic connection is opt-in", {
  withr::with_options(list(hql.autoload = NULL), {
    on_attach <- getFromNamespace(".onAttach", "hdfqlr")
    expect_message(on_attach("", "hdfqlr"), "Run hql_load\\(\\)")
  })
})


test_that("automatic connection loads the library when enabled", {
  withr::with_options(list(hql.autoload = TRUE), {
    connected <- FALSE
    local_mocked_bindings(
      hql_load = function() {
        connected <<- TRUE
      },
      .package = "hdfqlr"
    )

    on_attach <- getFromNamespace(".onAttach", "hdfqlr")
    expect_message(
      on_attach("", "dssrip2"),
      "HDFql native library loaded."
    )
    expect_true(connected)
  })
})


test_that("automatic connection failures are reported without blocking attach", {
  withr::with_options(list(hql.autoload = TRUE), {
    local_mocked_bindings(
      hql_load = function() {
        stop("library unavailable")
      },
      .package = "hdfqlr"
    )

    on_attach <- getFromNamespace(".onAttach", "hdfqlr")
    expect_message(
      on_attach("", "hdfqlr"),
      "Automatic HDFql connection could not be completed: library unavailable"
    )
  })
})
