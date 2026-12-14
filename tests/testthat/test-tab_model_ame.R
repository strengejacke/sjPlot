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

test_that("show.ame works for mixed models (default of avg_slopes)", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$hi <- as.integer(s$Reaction > 300)
  m <- suppressWarnings(lme4::glmer(hi ~ Days + (1 | Subject), data = s, family = stats::binomial()))
  ref <- suppressWarnings(marginaleffects::avg_slopes(m))
  tab <- suppressWarnings(tab_model(m, show.ame = TRUE, digits = 4))
  expect_true(grepl(sprintf("%.4f", ref$estimate), tab$page.content, fixed = TRUE))
})

test_that("show.ame uses the robust vcov of vcov.fun", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  g <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  ref <- as.data.frame(marginaleffects::avg_slopes(g, vcov = "HC3"))
  plain <- as.data.frame(marginaleffects::avg_slopes(g))
  tab <- tab_model(g, show.ame = TRUE, vcov.fun = "HC3", digits = 3)
  expect_true(grepl(sprintf("%.3f", abs(ref$conf.low)), tab$page.content, fixed = TRUE))
  expect_false(grepl(sprintf("%.3f", abs(plain$conf.low)), tab$page.content, fixed = TRUE))
})

test_that("show.ame warns for models where AMEs are not supported", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  p <- suppressMessages(MASS::polr(factor(gear) ~ wt + hp, data = mtcars))
  tab <- suppressWarnings(tab_model(p, show.ame = TRUE))
  expect_warning(tab_model(p, show.ame = TRUE), "not available")
  # no AME of the first outcome category in any row
  expect_false(grepl("0.4475", tab$page.content, fixed = TRUE))
  skip_if_not_installed("glmmTMB")
  z <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined + (1 | site), ziformula = ~mined, data = glmmTMB::Salamanders
  ))
  expect_warning(tab_model(z, show.ame = TRUE), "not available")
})
