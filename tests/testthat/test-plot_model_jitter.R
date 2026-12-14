test_that("jitter with two values jitters in one direction only", {
  m <- lm(mpg ~ wt, data = mtcars)
  point_layer <- function(p) {
    layers <- ggplot2::ggplot_build(p)$data
    layers[[which(vapply(layers, nrow, integer(1)) == nrow(mtcars))[1]]]
  }

  set.seed(1)
  p <- plot_model(m, type = "pred", terms = "wt", show.data = TRUE, jitter = c(0, 0.3))
  d <- point_layer(p)
  expect_identical(d$x, mtcars$wt)
  expect_gt(max(abs(d$y - mtcars$mpg)), 0)
  expect_lte(max(abs(d$y - mtcars$mpg)), 0.3)

  p <- plot_model(m, type = "pred", terms = "wt", show.data = TRUE, jitter = c(0.3, 0))
  d <- point_layer(p)
  expect_identical(d$y, mtcars$mpg)
  expect_gt(max(abs(d$x - mtcars$wt)), 0)
})

test_that("a range in terms extends the line beyond the data", {
  m <- lm(mpg ~ wt, data = mtcars)
  p <- plot_model(m, type = "pred", terms = "wt [1:7]", show.data = TRUE, jitter = c(0, 0.3))
  layers <- ggplot2::ggplot_build(p)$data
  line_x <- unlist(lapply(layers, function(d) if (nrow(d) != nrow(mtcars)) d$x))
  expect_identical(range(line_x), c(1, 7))
})
