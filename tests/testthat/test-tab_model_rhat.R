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
  mp <- as.data.frame(parameters::model_parameters(model, effects = "fixed"))
  ess_col <- intersect(c("ESS", "ESS_bulk", "ESS_tail"), colnames(mp))[1]

  # default is unchanged
  tab <- suppressWarnings(tab_model(model))
  expect_false(grepl(">Rhat<", tab$page.content, fixed = TRUE))
  expect_false(grepl(">ESS<", tab$page.content, fixed = TRUE))

  # Rhat and ESS columns, with values from model_parameters()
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
