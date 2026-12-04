test_that("plot_scatter matches character legend labels to their groups", {
  legend_labels <- function(data, ...) {
    scatter <- plot_scatter(data, wt, mpg, transmission, jitter = 0, ...)
    colour_scale <- ggplot2::ggplot_build(scatter)$plot$scales$get_scales("colour")
    breaks <- colour_scale$get_breaks()
    setNames(as.character(colour_scale$get_labels(breaks)), as.character(breaks))
  }

  cars <- transform(mtcars, transmission = ifelse(am == 1, "Manual", "Automatic"))
  expected <- c(Automatic = "Automatic", Manual = "Manual")
  expect_identical(legend_labels(cars), expected)
  expect_identical(legend_labels(cars[order(cars$am), ]), expected)

  alternative <- transform(cars, transmission = ifelse(am == 1, "Manual", "Not manual"))
  expect_identical(legend_labels(alternative), c(Manual = "Manual", `Not manual` = "Not manual"))

  filtered <- cars
  filtered$mpg[filtered$am == 1] <- NA_real_
  expect_no_warning(expect_identical(
    legend_labels(filtered), c(Automatic = "Automatic")
  ))

  ordered <- transform(cars, transmission = factor(transmission, levels = c("Manual", "Automatic")))
  expect_identical(legend_labels(ordered), rev(expected))

  labelled <- transform(cars, transmission = am)
  attr(labelled$transmission, "labels") <- c(Manual = 1, Automatic = 0)
  expect_identical(legend_labels(labelled), c(`0` = "Automatic", `1` = "Manual"))

  expect_identical(
    legend_labels(cars, legend.labels = c("Auto", "Stick")),
    c(Automatic = "Auto", Manual = "Stick")
  )
})
