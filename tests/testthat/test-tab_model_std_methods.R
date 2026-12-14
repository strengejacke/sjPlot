test_that("show.std accepts effectsize methods", {
  skip_on_cran()
  m <- stats::lm(mpg ~ cyl * hp, data = mtcars)
  for (meth in c("posthoc", "smart", "basic", "pseudo")) {
    ref <- as.data.frame(parameters::standardize_parameters(m, method = meth))
    d <- tidy_model(
      m, ci.lvl = 0.95, tf = NULL, type = "est", bpe = "median", robust = list(), facets = FALSE,
      show.zeroinf = TRUE, standardize = meth
    )
    expect_equal(d$estimate, ref$Std_Coefficient, tolerance = 1e-6, info = meth)
  }
  tab <- tab_model(m, show.std = "posthoc")
  expect_true(grepl("std. Beta", tab$page.content, fixed = TRUE))
  # estimates of the table are the post hoc standardized coefficients
  ref <- parameters::standardize_parameters(m, method = "posthoc")
  expect_true(grepl(sprintf("%.2f", ref$Std_Coefficient[4]), tab$page.content, fixed = TRUE))
})

test_that("show.std = 'std' still refits the model", {
  m <- stats::lm(mpg ~ cyl * hp, data = mtcars)
  d <- tidy_model(m, ci.lvl = 0.95, tf = NULL, type = "est", bpe = "median", robust = list(), facets = FALSE,
                  show.zeroinf = TRUE, standardize = "refit")
  ref <- stats::coef(stats::lm(scale(mpg) ~ scale(cyl) * scale(hp), data = mtcars))
  expect_equal(d$estimate, unname(ref), tolerance = 1e-6)
})

test_that("show.std methods without refit reject std.response = FALSE", {
  m <- stats::lm(mpg ~ cyl * hp, data = mtcars)
  expect_error(tab_model(m, show.std = "posthoc", std.response = FALSE), "std.response")
  # refit methods still honour std.response
  expect_no_error(tab_model(m, show.std = "std", std.response = FALSE))
})
