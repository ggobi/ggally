test_that("ggpairs converts maps without deprecated fortify", {
  skip_if_not_installed("ggplot2", "4.0.0")
  skip_if_not_installed("maps")
  rlang::local_options(lifecycle_verbosity = "error")

  map <- maps::map("state", regions = "rhode island", plot = FALSE, fill = TRUE)
  columns <- c("long", "lat")
  pm <- ggpairs(map, columns = columns, progress = FALSE)
  expect_equal(pm$data[columns], ggplot2::map_data(map)[columns])
})

test_that("fix_data fortifies other inputs once", {
  calls <- 0L
  rlang::local_bindings(
    fortify.ggally_test_input = function(model, data, ...) {
      calls <<- calls + 1L
      data.frame(label = c("a", "b"))
    },
    .env = globalenv()
  )

  result <- fix_data(structure(list(), class = "ggally_test_input"))
  expect_identical(calls, 1L)
  expect_identical(result$label, factor(c("a", "b")))
})
