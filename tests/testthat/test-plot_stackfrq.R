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
