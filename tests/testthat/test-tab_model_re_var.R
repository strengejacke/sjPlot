skip_on_cran()
skip_if_not_installed("lme4")
skip_if_not_installed("insight", minimum_version = "1.0.0")

# counts how often insight refits the null model while tab_model() runs
count_null_models <- function(model, ...) {
  calls <- 0
  testthat::local_mocked_bindings(
    null_model = function(...) {
      calls <<- calls + 1
      NULL
    },
    .package = "insight"
  )
  out <- suppressWarnings(tab_model(model, ...))
  list(calls = calls, out = out)
}

test_that("tab_model() does not refit a null model for show.re.var of a binomial glmer, #697", {
  data(cbpp, package = "lme4")
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial
  )

  res <- count_null_models(m, show.re.var = TRUE, show.icc = FALSE, show.r2 = FALSE)
  expect_identical(res$calls, 0)

  # shown values are the same as with the full variance decomposition
  vars <- suppressWarnings(insight::get_variance(m))
  expect_equal(sjPlot:::get_re_variances(m, skip_null_model = TRUE), vars, tolerance = 1e-8)
  expect_match(res$out$knitr, sprintf(">%.2f<", vars$var.residual), fixed = TRUE)
  expect_match(res$out$knitr, sprintf(">%.2f<", vars$var.intercept[[1]]), fixed = TRUE)

  # ICC and R2 still use the null model
  res <- count_null_models(m, show.re.var = TRUE, show.icc = TRUE, show.r2 = FALSE)
  expect_identical(res$calls, 1)
  res <- count_null_models(m, show.re.var = TRUE, show.icc = FALSE, show.r2 = TRUE)
  expect_identical(res$calls, 1)
})

test_that("tab_model() keeps the null model where the residual variance needs it, #697", {
  d <- transform(InsectSprays, tx = rep(1:12, each = 6))
  m <- lme4::glmer(count ~ spray + (1 | tx), data = d, family = poisson)
  res <- count_null_models(m, show.re.var = TRUE, show.icc = FALSE, show.r2 = FALSE)
  expect_identical(res$calls, 1)
  expect_false(sjPlot:::needs_null_model(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)))
  expect_true(sjPlot:::needs_null_model(m))
})

test_that("get_re_variances() equals get_variance() for Gamma and glmmTMB binomial models, #697", {
  skip_if_not_installed("glmmTMB")
  data(cbpp, package = "lme4")
  m <- glmmTMB::glmmTMB(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial
  )
  expect_false(sjPlot:::needs_null_model(m))
  expect_equal(
    sjPlot:::get_re_variances(m, skip_null_model = TRUE),
    suppressWarnings(insight::get_variance(m)),
    tolerance = 1e-8
  )
})
