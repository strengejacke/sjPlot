test_that("two ci.lvl values draw an inner and an outer interval", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  p <- plot_model(m, ci.lvl = c(0.83, 0.95))
  d <- p$data
  ref95 <- stats::confint(m, level = 0.95)[c("wt", "hp"), ]
  ref83 <- stats::confint(m, level = 0.83)[c("wt", "hp"), ]
  expect_equal(d$conf.low, unname(ref95[, 1]), tolerance = 1e-6)
  expect_equal(d$conf.low.inner, unname(ref83[, 1]), tolerance = 1e-6)
  expect_equal(d$conf.high.inner, unname(ref83[, 2]), tolerance = 1e-6)
  geoms <- vapply(p$layers, function(l) class(l$geom)[1], character(1))
  expect_true("GeomLinerange" %in% geoms)
  expect_s3_class(ggplot2::ggplot_build(p), "ggplot2::ggplot_built")
})

test_that("inner intervals are transformed with exp", {
  g <- stats::glm(am ~ wt + hp, data = mtcars, family = stats::binomial())
  d <- suppressMessages(plot_model(g, ci.lvl = c(0.8, 0.95))$data)
  ref <- exp(suppressMessages(stats::confint(g, level = 0.8))[c("wt", "hp"), 1])
  expect_equal(d$conf.low.inner, unname(ref), tolerance = 1e-6)
  expect_true(all(d$conf.low.inner >= d$conf.low))
})

test_that("a single ci.lvl is unchanged", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  expect_null(plot_model(m)$data$conf.low.inner)
})

test_that("plot_models() rejects two ci.lvl values", {
  m1 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  m2 <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  expect_error(plot_models(m1, m2, ci.lvl = c(0.83, 0.95)), "single value")
})
