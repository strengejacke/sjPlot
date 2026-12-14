test_that("plot_model() shows p-stars without values when show.p is set explicitly", {
  m <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  label_layers <- function(p) {
    Filter(function(l) inherits(l$geom, "GeomText"), p$layers)
  }

  # default: no labels
  expect_length(label_layers(plot_model(m)), 0)
  # values only: unchanged, estimates without stars
  p <- plot_model(m, show.values = TRUE, show.p = FALSE)
  expect_false(any(grepl("*", p$data$p.label, fixed = TRUE)))
  expect_length(label_layers(p), 1)

  # explicit show.p = TRUE without values: stars only
  p <- plot_model(m, show.p = TRUE)
  expect_length(label_layers(p), 1)
  expect_identical(p$data$p.label[p$data$term == "wt"], "***")
  expect_identical(p$data$p.label[p$data$term == "qsec"], "**")

  # values and stars: unchanged
  p <- plot_model(m, show.values = TRUE, show.p = TRUE)
  expect_match(p$data$p.label[p$data$term == "wt"], "^-?[0-9.]+ [*]{3}$")
})
