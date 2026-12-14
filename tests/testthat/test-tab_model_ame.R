test_that("show.ame adds average marginal effects", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- mtcars
  d$cyl <- factor(d$cyl)
  g <- stats::glm(am ~ wt + cyl + hp, data = d, family = stats::binomial())
  ref <- as.data.frame(marginaleffects::avg_slopes(g))
  tab <- tab_model(g, show.ame = TRUE)
  expect_true(grepl(">AME<", tab$page.content, fixed = TRUE))
  expect_true(grepl(">AME CI<", tab$page.content, fixed = TRUE))
  # AME of numeric and factor terms are shown with the terms of the table
  tab <- tab_model(g, show.ame = TRUE, digits = 4)
  for (v in ref$estimate) {
    expect_true(grepl(sprintf("%.4f", abs(v)), tab$page.content, fixed = TRUE), info = v)
  }
  # default output has no AME columns
  expect_false(grepl(">AME<", tab_model(g)$page.content, fixed = TRUE))
})

test_that("show.ame works for mixed models with fixed effects only", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$hi <- as.integer(s$Reaction > 300)
  m <- suppressWarnings(lme4::glmer(hi ~ Days + (1 | Subject), data = s, family = stats::binomial()))
  ref <- suppressWarnings(marginaleffects::avg_slopes(m, re.form = NA))
  tab <- suppressWarnings(tab_model(m, show.ame = TRUE, digits = 4))
  expect_true(grepl(sprintf("%.4f", ref$estimate), tab$page.content, fixed = TRUE))
})
