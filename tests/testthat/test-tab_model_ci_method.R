test_that("tab_model p.val selects the CI method of negative binomial models", {
  skip_on_cran()
  skip_if_not_installed("MASS")

  set.seed(2)
  y <- MASS::rnegbin(500, mu = 1.8, theta = 0.7266)
  group <- sample(c(rep("GroupA", 450), rep("GroupB", 47), rep("GroupC", 3)))
  m <- MASS::glm.nb(y ~ group, data = data.frame(y, group))

  mp_wald <- as.data.frame(parameters::model_parameters(m, ci_method = "wald", verbose = FALSE))
  mp_prof <- as.data.frame(parameters::model_parameters(m, ci_method = "profile", verbose = FALSE))
  fmt <- function(mp) sprintf("%.3f&nbsp;&ndash;&nbsp;%.3f", mp$CI_low[1], mp$CI_high[1])
  expect_false(fmt(mp_wald) == fmt(mp_prof))

  # intercept CI, p-values are Wald in both cases
  tab_wald <- tab_model(m, transform = NULL, p.val = "wald", digits = 3)
  expect_true(grepl(fmt(mp_wald), tab_wald$page.content, fixed = TRUE))
  expect_false(grepl(fmt(mp_prof), tab_wald$page.content, fixed = TRUE))

  # default: profile-likelihood CIs
  tab_default <- tab_model(m, transform = NULL, digits = 3)
  expect_true(grepl(fmt(mp_prof), tab_default$page.content, fixed = TRUE))
  expect_equal(mp_wald$p, mp_prof$p, tolerance = 1e-8)
})
