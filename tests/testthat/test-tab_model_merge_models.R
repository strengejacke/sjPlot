count_hits <- function(x, pattern) {
  lengths(regmatches(x, gregexpr(pattern, x, fixed = TRUE)))
}

test_that("merge.models stacks models in one column set", {
  skip_on_cran()
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ hp, data = mtcars)
  m3 <- stats::lm(mpg ~ wt + hp, data = mtcars)

  tab_sep <- tab_model(m1, m2, m3)
  tab <- tab_model(m1, m2, m3, merge.models = list(1:2))
  # two column sets instead of three
  expect_identical(count_hits(tab_sep$page.content, "<th colspan="), 3L)
  expect_identical(count_hits(tab$page.content, "<th colspan="), 2L)
  # stacked estimates are those of the separate models
  for (v in c(coef(m1)[2], coef(m2)[2], coef(m3)[2:3])) {
    expect_true(grepl(sprintf("%.2f", abs(v)), tab$page.content, fixed = TRUE))
  }
  # one intercept row of the first set of columns
  expect_identical(count_hits(tab$page.content, "(Intercept)"), 1L)
  # term rows: wt and hp appear once each in the first column
  expect_identical(count_hits(tab$page.content, ">wt<"), 1L)
  expect_identical(count_hits(tab$page.content, ">hp<"), 1L)
})

test_that("merge.models refuses models that share terms", {
  m1 <- stats::lm(mpg ~ wt + cyl, data = mtcars)
  m2 <- stats::lm(mpg ~ hp + cyl, data = mtcars)
  m3 <- stats::lm(mpg ~ wt + hp + cyl, data = mtcars)
  expect_error(tab_model(m1, m2, m3, merge.models = list(1:2)), "share the term")
  # no shared terms: works, and the third model is not mixed into the rows
  m4 <- stats::lm(mpg ~ hp, data = mtcars)
  m5 <- stats::lm(mpg ~ wt, data = mtcars)
  tab <- tab_model(m5, m4, m3, merge.models = list(1:2))
  expect_identical(count_hits(tab$page.content, ">hp<"), 1L)
})

test_that("merge.models leaves summary cells of stacked models empty", {
  m1 <- stats::lm(mpg ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ hp, data = mtcars)
  m3 <- stats::lm(mpg ~ wt + hp, data = mtcars)
  tab <- tab_model(m1, m2, m3, merge.models = list(1:2))
  expect_false(grepl(">NA<", tab$page.content, fixed = TRUE))
  expect_true(grepl("&nbsp;</td>", tab$page.content, fixed = TRUE))
  # summaries of the unstacked model remain
  expect_true(grepl(">32<", tab$page.content, fixed = TRUE))
  tab_all <- tab_model(m1, m2, merge.models = list(1:2))
  expect_false(grepl("Observations", tab_all$page.content, fixed = TRUE))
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
