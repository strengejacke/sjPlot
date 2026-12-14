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

test_that("emph.ci bolds Bayesian estimates whose credible interval excludes zero", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + drat,
    data = mtcars,
    chains = 1,
    iter = 300,
    refresh = 0,
    seed = 1
  ))
  plain <- suppressWarnings(tab_model(model))
  expect_false(grepl("<strong>", plain$page.content, fixed = TRUE))

  tab <- suppressWarnings(tab_model(model, emph.ci = TRUE))
  ci <- as.data.frame(bayestestR::ci(model, ci = 0.95))
  excl <- ci$CI_low > 0 | ci$CI_high < 0
  n_bold <- lengths(regmatches(tab$page.content, gregexpr("<strong>", tab$page.content, fixed = TRUE)))
  expect_identical(n_bold, sum(excl))
  expect_error(suppressWarnings(tab_model(model, emph.ci = "x")), "emph.ci")
})
