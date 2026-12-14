# Helper: text of all HTML table cells, with entities replaced by plain text.
table_cells <- function(tab) {
  x <- tab$page.content
  x <- gsub("&#45;", "-", x, fixed = TRUE)
  x <- gsub("&nbsp;&ndash;&nbsp;", " to ", x, fixed = TRUE)
  x <- gsub("<[^>]*>", "\n", x)
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&nbsp;", " ", x, fixed = TRUE)
  x <- trimws(strsplit(x, "\n", fixed = TRUE)[[1]])
  x[nzchar(x)]
}

test_that("tab_model uses the robust covariance matrix for SE and CI of glm models (#902)", {
  skip_if_not_installed("sandwich")
  set.seed(1)
  n <- 300
  d <- data.frame(x1 = stats::rnorm(n), x2 = stats::rnorm(n), g = rep(1:30, each = 10))
  u <- stats::rnorm(30)[d$g]
  d$y <- stats::rbinom(n, 1, stats::plogis(-0.3 + 0.7 * d$x1 + 0.4 * d$x2 + u))
  m <- stats::glm(y ~ x1 + x2, family = stats::binomial(), data = d)

  tab <- tab_model(m, vcov.fun = "HC", vcov.args = list(type = "HC1"), transform = NULL, show.se = TRUE)
  cells <- table_cells(tab)

  # reference: Wald intervals from sandwich::vcovHC(), as in lmtest::coefci()
  se_robust <- sqrt(diag(sandwich::vcovHC(m, type = "HC1")))
  se_naive <- sqrt(diag(stats::vcov(m)))
  ci_robust <- stats::coef(m) + outer(se_robust, stats::qnorm(c(0.025, 0.975)))
  ci_naive <- stats::coef(m) + outer(se_naive, stats::qnorm(c(0.025, 0.975)))
  fmt <- function(ci) sprintf("%.2f to %.2f", ci[, 1], ci[, 2])

  expect_true(all(sprintf("%.2f", se_robust) %in% cells))
  expect_true(all(fmt(ci_robust) %in% cells))
  differs <- fmt(ci_naive) != fmt(ci_robust)
  expect_true(any(differs))
  expect_false(any(fmt(ci_naive)[differs] %in% cells))
})

test_that("tab_model(show.ci = FALSE) drops the CI column without error (#824)", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  tab <- tab_model(m, show.ci = FALSE)
  cells <- table_cells(tab)
  expect_false("CI" %in% cells)
  expect_true(sprintf("%.2f", stats::coef(m)[["wt"]]) %in% cells)
  expect_true("CI" %in% table_cells(tab_model(m)))

  m2 <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  expect_false("CI" %in% table_cells(tab_model(m2, show.ci = FALSE)))

  skip_if_not_installed("lme4")
  m3 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_false("CI" %in% table_cells(suppressMessages(tab_model(m3, show.ci = FALSE))))
})

test_that("tab_model works for gam models with and without smooth terms (#871, #847)", {
  skip_if_not_installed("mgcv")
  m_smooth <- mgcv::gam(mpg ~ s(wt) + hp, data = mtcars)
  cells <- table_cells(tab_model(m_smooth))
  expect_true("Smooth term (wt)" %in% cells)
  expect_true(sprintf("%.2f", stats::coef(m_smooth)[["hp"]]) %in% cells)

  m_param <- mgcv::gam(mpg ~ wt + hp, data = mtcars)
  cells <- table_cells(tab_model(m_param))
  expect_false(any(grepl("Smooth term", cells, fixed = TRUE)))
  expect_true(all(sprintf("%.2f", stats::coef(m_param)[c("wt", "hp")]) %in% cells))
  expect_s3_class(plot_model(m_param), "ggplot")

  m_only <- mgcv::gam(mpg ~ s(wt), data = mtcars)
  expect_true("Smooth term (wt)" %in% table_cells(tab_model(m_only)))
})

test_that("tab_model adds AIC and AICc rows for lm and gls models (#911)", {
  m <- stats::lm(mpg ~ wt, data = mtcars)
  cells <- table_cells(tab_model(m, show.aic = TRUE, show.aicc = TRUE))
  expect_true("AIC" %in% cells)
  expect_true("AICc" %in% cells)
  expect_true(sprintf("%.3f", stats::AIC(m)) %in% cells)
  expect_true(sprintf("%.3f", performance::performance_aicc(m)) %in% cells)
  expect_false("AIC" %in% table_cells(tab_model(m)))

  skip_if_not_installed("nlme")
  g <- nlme::gls(mpg ~ wt, data = mtcars)
  cells <- table_cells(tab_model(g, show.aic = TRUE))
  # gls models are refitted with ML before AIC is computed
  expect_true(sprintf("%.3f", stats::AIC(stats::update(g, method = "ML"))) %in% cells)
})

test_that("tab_model(bpe) selects mean or median of the posterior (#814)", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  m <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    chains = 1,
    iter = 300,
    refresh = 0,
    seed = 1
  ))
  draws <- as.data.frame(m)[["wt"]]
  expect_false(sprintf("%.2f", stats::median(draws)) == sprintf("%.2f", mean(draws)))
  cells_median <- table_cells(suppressWarnings(tab_model(m)))
  cells_mean <- table_cells(suppressWarnings(tab_model(m, bpe = "mean")))
  expect_true(sprintf("%.2f", stats::median(draws)) %in% cells_median)
  expect_false(sprintf("%.2f", mean(draws)) %in% cells_median)
  expect_true(sprintf("%.2f", mean(draws)) %in% cells_mean)
  expect_false(sprintf("%.2f", stats::median(draws)) %in% cells_mean)
})

test_that("tab_model(digits.p) rounds p-values to the requested digits (#789)", {
  set.seed(20)
  m <- stats::lm(extra ~ group, data = sleep[sample(nrow(sleep), 20, replace = TRUE), ])
  p <- summary(m)$coefficients["group2", "Pr(>|t|)"]
  expect_gt(p, 0.01)
  expect_lt(p, 0.1)

  cells <- table_cells(tab_model(m, digits.p = 1))
  expect_true("<0.1" %in% cells)
  expect_false("<0.001" %in% cells)
  expect_true(sprintf("%.1f", summary(m)$coefficients["(Intercept)", "Pr(>|t|)"]) %in% cells)

  cells <- table_cells(tab_model(m, digits.p = 2))
  expect_true(sprintf("%.2f", p) %in% cells)
})

test_that("tab_model(p.style = 'numeric') prints the F-statistic without stars (#378)", {
  m <- stats::lm(mpg ~ wt + hp, data = mtcars)
  tab <- tab_model(m, show.fstat = TRUE, p.style = "numeric")
  expect_true("69.211 (df = 2, 29)" %in% table_cells(tab))
  expect_false(grepl("*", tab$page.content, fixed = TRUE))

  tab_stars <- tab_model(m, show.fstat = TRUE, p.style = "stars")
  expect_true(grepl("<sup>*", tab_stars$page.content, fixed = TRUE))
})

test_that("tab_model reports the robust SE of coxph models with cluster() (#751)", {
  skip_if_not_installed("survival")
  m <- survival::coxph(
    survival::Surv(time, status) ~ sex + cluster(ph.ecog),
    data = survival::lung
  )
  cf <- summary(m)$coefficients
  ci_robust <- exp(cf[, "coef"] + c(-1, 1) * stats::qnorm(0.975) * cf[, "robust se"])
  ci_naive <- exp(cf[, "coef"] + c(-1, 1) * stats::qnorm(0.975) * cf[, "se(coef)"])
  cells <- table_cells(tab_model(m))
  expect_true(sprintf("%.2f to %.2f", ci_robust[1], ci_robust[2]) %in% cells)
  expect_false(sprintf("%.2f to %.2f", ci_naive[1], ci_naive[2]) %in% cells)
  expect_true(sprintf("%.2f", exp(cf[, "coef"])) %in% cells)
})

test_that("tab_model works for bglmerMod models (#673)", {
  skip_if_not_installed("blme")
  set.seed(2)
  d <- data.frame(
    State = factor(sample(LETTERS[1:5], 100, replace = TRUE)),
    Gender = stats::rbinom(100, 1, 0.5),
    Party = stats::rbinom(100, 1, 0.5),
    W = stats::runif(100, -0.1, 1)
  )
  m <- suppressWarnings(blme::bglmer(Gender ~ W * Party + (1 | State), data = d, family = stats::binomial()))
  cells <- table_cells(suppressMessages(tab_model(m)))
  expect_true("Odds Ratios" %in% cells)
  expect_true(sprintf("%.2f", exp(lme4::fixef(m)[["W"]])) %in% cells)
  expect_true("Random Effects" %in% cells)
})
