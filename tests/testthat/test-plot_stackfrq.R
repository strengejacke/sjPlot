test_that("plot_stackfrq sorts factor items with non-numeric categories", {
  f <- function(x) factor(x, levels = c("no", "maybe", "yes"))
  items <- data.frame(
    V1 = f(c("no", "no", "yes", "maybe")),
    V2 = f(c("yes", "yes", "yes", "no")),
    V3 = f(c("no", "maybe", "maybe", "maybe"))
  )
  item_order <- function(sort.frq) {
    p <- suppressMessages(plot_stackfrq(items, sort.frq = sort.frq))
    as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels())
  }

  asc <- item_order("last.asc")
  expect_identical(asc, c("V2 (n=4)", "V1 (n=4)", "V3 (n=4)"))
  expect_identical(item_order("last.desc"), rev(asc))
})

test_that("plot_stackfrq sorts by the lowest value when the first item lacks it", {
  items <- data.frame(
    a = c(2, 3, 4, 4, 2),
    b = c(1, 2, 3, 4, 1),
    c = c(1, 1, 1, 4, 4)
  )
  p <- suppressMessages(plot_stackfrq(items, sort.frq = "first.asc"))
  expect_identical(
    as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()),
    c("a (n=5)", "b (n=5)", "c (n=5)")
  )
})

test_that("plot_stackfrq sorts items by their mean", {
  items <- data.frame(
    a = c(1, 1, 2, 4, 4),
    b = c(1, 1, 1, 2, 4),
    c = c(3, 4, 4, 4, 2)
  )
  means <- colMeans(items)
  item_order <- function(sort.frq) {
    p <- suppressMessages(plot_stackfrq(items, sort.frq = sort.frq))
    as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels())
  }
  expected <- paste0(names(sort(means)), " (n=5)")
  expect_identical(item_order("mean.asc"), expected)
  expect_identical(item_order("mean.desc"), rev(expected))
})
