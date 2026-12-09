test_that("tab_model does not print significance stars for Bayesian models", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = mtcars,
    chains = 1,
    iter = 200,
    refresh = 0,
    seed = 1
  ))
  tab <- suppressWarnings(tab_model(model, p.style = "stars"))
  expect_false(grepl("<sup>*", tab$page.content, fixed = TRUE))
})
