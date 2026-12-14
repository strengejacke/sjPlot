skip_on_cran()
skip_if_not_installed("ggeffects")
skip_if_not(
  "discrete_x" %in% names(formals(utils::getS3method("plot", "ggeffects", envir = asNamespace("ggeffects")))),
  "ggeffects version without `discrete_x`"
)

set.seed(123)
d <- data.frame(g = sample(c(-0.5, 0.5), 200, replace = TRUE))
d$y <- 1 + d$g + rnorm(200)
m <- lm(y ~ g, data = d)

layers <- function(p) vapply(p$layers, function(l) class(l$geom)[1], character(1))

test_that("plot_model() draws numeric two-value terms as points with discrete_x", {
  p <- plot_model(m, type = "pred", terms = "g [-0.5, 0.5]")
  expect_true("GeomLine" %in% layers(p))

  p <- plot_model(m, type = "pred", terms = "g [-0.5, 0.5]", discrete_x = TRUE)
  expect_true("GeomPoint" %in% layers(p))
  expect_true("GeomErrorbar" %in% layers(p))
  expect_false("GeomLine" %in% layers(p))
})

test_that("plot_model() passes discrete_x for interaction plots", {
  d$h <- factor(sample(c("a", "b"), 200, replace = TRUE))
  m2 <- lm(y ~ g * h, data = d)
  p <- plot_model(m2, type = "int", terms = c("g [-0.5, 0.5]", "h"), discrete_x = TRUE)
  expect_false("GeomLine" %in% layers(p))
  expect_true("GeomErrorbar" %in% layers(p))
})
