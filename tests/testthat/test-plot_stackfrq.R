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
  # axis labels run from bottom to top: the lowest mean is at the top for
  # "mean.asc", as the item with the most low answers is for "first.asc"
  expected <- paste0(names(sort(means, decreasing = TRUE)), " (n=5)")
  expect_identical(item_order("mean.asc"), expected)
  expect_identical(item_order("mean.desc"), rev(expected))
  expect_identical(item_order("mean.asc"), item_order("last.asc"))
})

test_that("plot_stackfrq sorts factor items with text levels by their mean", {
  f <- function(x) factor(x, levels = c("no", "maybe", "yes"))
  items <- data.frame(
    V1 = f(c("no", "no", "yes", "maybe")),
    V2 = f(c("yes", "yes", "yes", "no")),
    V3 = f(c("no", "maybe", "maybe", "maybe"))
  )
  # level positions give the means V3 = 1.25, V1 = 1.75, V2 = 2.5
  items$V3 <- f(c("no", "no", "no", "maybe"))
  expect_no_warning(p <- suppressMessages(plot_stackfrq(items, sort.frq = "mean.desc")))
  expect_identical(
    as.character(ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y$get_labels()),
    c("V3 (n=4)", "V1 (n=4)", "V2 (n=4)")
  )
})
