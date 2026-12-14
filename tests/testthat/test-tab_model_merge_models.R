test_that("merge.models stacks models in one column set", {
  skip_on_cran()
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ hp, data = mtcars)
  m3 <- stats::lm(mpg ~ wt + hp, data = mtcars)

  tab_sep <- tab_model(m1, m2, m3)
  tab <- tab_model(m1, m2, m3, merge.models = list(1:2))
  # two column sets instead of three
  expect_equal(
    lengths(regmatches(tab_sep$page.content, gregexpr("<th colspan=\"[0-9]+\"", tab_sep$page.content))),
    3
  )
  expect_equal(
    lengths(regmatches(tab$page.content, gregexpr("<th colspan=\"[0-9]+\"", tab$page.content))),
    2
  )
  # stacked estimates are those of the separate models
  for (v in c(coef(m1)[2], coef(m2)[2], coef(m3)[2:3])) {
    expect_true(grepl(sprintf("%.2f", abs(v)), tab$page.content, fixed = TRUE))
  }
  # one intercept row of the first set of columns
  expect_equal(lengths(regmatches(tab$page.content, gregexpr("(Intercept)", tab$page.content, fixed = TRUE))), 1)
  # term rows: wt and hp appear once each in the first column
  expect_equal(lengths(regmatches(tab$page.content, gregexpr(">wt<", tab$page.content))), 1)
  expect_equal(lengths(regmatches(tab$page.content, gregexpr(">hp<", tab$page.content))), 1)
})

test_that("merge.models validates its input", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ hp, data = mtcars)
  expect_error(tab_model(m1, m2, merge.models = list(1:3)), "merge.models")
  expect_error(tab_model(m1, m2, merge.models = list(1:2, 2)), "merge.models")
})

test_that("merge.models handles Cox models", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung
  c1 <- survival::coxph(survival::Surv(time, status) ~ sex, data = d)
  c2 <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  c3 <- survival::coxph(survival::Surv(time, status) ~ sex + age, data = d)
  tab <- tab_model(c1, c2, c3, merge.models = list(1:2))
  expect_s3_class(tab, "sjTable")
  expect_true(grepl(sprintf("%.2f", exp(coef(c3)[["age"]])), tab$page.content, fixed = TRUE))
})
