test_that("plot_model(type = 'int') supports transformed interaction terms", {
  set.seed(2)
  d <- data.frame(y = rnorm(150), x = rexp(150) + 1, g = gl(3, 50, labels = c("a", "b", "c")))
  formulas <- c(
    "y ~ log(x) * g",
    "y ~ g * log(x)",
    "y ~ I(x^2) * g",
    "y ~ round(x, 1) * g",
    "y ~ scale(x, center = FALSE) * g"
  )
  for (f in formulas) {
    m <- stats::lm(stats::as.formula(f), data = d)
    p <- suppressMessages(plot_model(m, type = "int"))
    expect_s3_class(p, "ggplot")
  }
})

test_that("plot_model(type = 'int') supports a transformed predictor in mixed models", {
  skip_if_not_installed("lme4")
  set.seed(2)
  d <- data.frame(
    y = rnorm(200), x = rexp(200) + 1, g = gl(2, 100, labels = c("a", "b")),
    id = gl(20, 10)
  )
  m <- suppressMessages(lme4::lmer(y ~ log(x, base = 2) * g + (1 | id), data = d))
  p <- suppressMessages(plot_model(m, type = "int"))
  expect_s3_class(p, "ggplot")
})

test_that("plot_model(type = 'int') supports scale() in mixed models (#940)", {
  skip_if_not_installed("lme4")
  m <- suppressMessages(suppressWarnings(
    lme4::lmer(mpg ~ scale(hp) * wt + (1 | cyl), data = mtcars)
  ))
  p <- suppressMessages(plot_model(m, type = "int"))
  expect_s3_class(p, "ggplot")
})
