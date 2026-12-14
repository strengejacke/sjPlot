test_that("tab_model shows Rhat and ESS of Bayesian models on request", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("parameters")
  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + hp,
    data = mtcars,
    chains = 2,
    iter = 500,
    refresh = 0,
    seed = 1
  ))
  mp <- as.data.frame(bayestestR::diagnostic_posterior(model, diagnostic = c("ESS", "Rhat"), effects = "fixed"))
  ess_col <- intersect(c("ESS", "ESS_bulk", "ESS_tail"), colnames(mp))[1]

  # default is unchanged
  tab <- suppressWarnings(tab_model(model))
  expect_false(grepl(">Rhat<", tab$page.content, fixed = TRUE))
  expect_false(grepl(">ESS<", tab$page.content, fixed = TRUE))

  # Rhat and ESS columns, with values from bayestestR::diagnostic_posterior()
  tab <- suppressWarnings(tab_model(model, show.rhat = TRUE, show.ess = TRUE))
  expect_true(grepl(">Rhat<", tab$page.content, fixed = TRUE))
  expect_true(grepl(">ESS<", tab$page.content, fixed = TRUE))
  for (i in seq_len(nrow(mp))) {
    expect_true(grepl(sprintf("%.3f", mp$Rhat[i]), tab$page.content, fixed = TRUE))
    expect_true(grepl(sprintf("%.0f", mp[[ess_col]][i]), tab$page.content, fixed = TRUE))
  }

  # custom heading
  tab <- suppressWarnings(tab_model(model, show.rhat = TRUE, string.rhat = "R-hat"))
  expect_true(grepl(">R-hat<", tab$page.content, fixed = TRUE))

  # frequentist models ignore the argument
  expect_silent(tab_model(lm(mpg ~ wt, data = mtcars), show.rhat = TRUE))
})

test_that("tab_model shows Rhat and ESS for neg_binomial_2 models", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("bayestestR")
  set.seed(1)
  d <- data.frame(x = rnorm(60))
  d$y <- rnbinom(60, mu = exp(1 + 0.3 * d$x), size = 3)
  model <- suppressWarnings(rstanarm::stan_glm(
    y ~ x,
    data = d,
    family = rstanarm::neg_binomial_2(),
    chains = 2,
    iter = 300,
    refresh = 0,
    seed = 1
  ))
  dp <- as.data.frame(bayestestR::diagnostic_posterior(model, diagnostic = c("ESS", "Rhat"), effects = "fixed"))
  tab <- suppressWarnings(tab_model(model, show.rhat = TRUE, show.ess = TRUE))
  expect_true(grepl(">Rhat<", tab$page.content, fixed = TRUE))
  expect_true(grepl(">ESS<", tab$page.content, fixed = TRUE))
  for (i in seq_len(nrow(dp))) {
    expect_true(grepl(sprintf("%.3f", dp$Rhat[i]), tab$page.content, fixed = TRUE))
    expect_true(grepl(sprintf("%.0f", dp$ESS_tail[i]), tab$page.content, fixed = TRUE))
  }
})

test_that("tab_model warns when Rhat and ESS cannot be computed", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("bayestestR")
  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    chains = 2,
    iter = 200,
    refresh = 0,
    seed = 1
  ))
  testthat::local_mocked_bindings(
    diagnostic_posterior = function(...) stop("failed", call. = FALSE),
    .package = "bayestestR"
  )
  expect_warning(
    tab_model(model, show.rhat = TRUE),
    regexp = "convergence diagnostics"
  )
})
