test_that("color.by.sign colors estimates by their sign in plot_models()", {
  m1 <- stats::lm(mpg ~ wt + qsec, data = mtcars)
  m2 <- stats::lm(disp ~ wt + qsec, data = mtcars)
  p <- plot_models(m1, m2, color.by.sign = TRUE, colors = c("red", "blue"))
  d <- p$data
  expect_identical(as.character(d$sign), ifelse(d$estimate > 0, "positive", "negative"))
  b <- ggplot2::ggplot_build(p)
  pts <- b$data[[2]]
  expect_setequal(unique(pts$colour), c("red", "blue"))
  expect_identical(pts$colour, ifelse(d$estimate > 0, "blue", "red")[seq_len(nrow(pts))])
})

test_that("color.by.sign keeps the color of the sign if all estimates have one sign", {
  m1 <- stats::lm(mpg ~ qsec + drat, data = mtcars)
  m2 <- stats::lm(mpg ~ qsec + am, data = mtcars)
  p <- plot_models(m1, m2, color.by.sign = TRUE, colors = c("red", "blue"))
  expect_true(all(p$data$estimate > 0))
  pts <- ggplot2::ggplot_build(p)$data[[2]]
  expect_setequal(unique(pts$colour), "blue")
  m3 <- stats::lm(mpg ~ wt + cyl, data = mtcars)
  m4 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  p2 <- plot_models(m3, m4, color.by.sign = TRUE, colors = c("red", "blue"))
  expect_true(all(p2$data$estimate < 0))
  expect_setequal(unique(ggplot2::ggplot_build(p2)$data[[2]]$colour), "red")
})

test_that("sign is evaluated on the exponentiated scale for glm", {
  g1 <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  g2 <- stats::glm(vs ~ wt, data = mtcars, family = stats::binomial())
  d <- suppressMessages(plot_models(g1, g2, color.by.sign = TRUE)$data)
  expect_identical(as.character(d$sign), ifelse(d$estimate > 1, "positive", "negative"))
})

test_that("default coloring by model is unchanged", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(disp ~ wt, data = mtcars)
  expect_null(plot_models(m1, m2)$data$sign)
})
