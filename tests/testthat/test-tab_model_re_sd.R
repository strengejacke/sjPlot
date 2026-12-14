skip_if_not_installed("lme4")

test_that("show.re.sd prints random effect standard deviations", {
  m <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy))
  vc <- lme4::VarCorr(m)
  sds <- sprintf("%.2f", c(stats::sigma(m), attr(vc$Subject, "stddev")))

  html <- suppressMessages(tab_model(m, show.re.sd = TRUE)$page.content)
  for (i in sds) {
    expect_true(grepl(sprintf(">%s<", i), html, fixed = TRUE), info = i)
  }
  expect_false(grepl("&sigma;<sup>2</sup>", html, fixed = TRUE))
  expect_true(grepl("(SD)", html, fixed = TRUE))

  # variances are the default
  html <- suppressMessages(tab_model(m)$page.content)
  expect_true(grepl(sprintf(">%.2f<", stats::sigma(m)^2), html, fixed = TRUE))
  expect_false(grepl("(SD)", html, fixed = TRUE))
})

test_that("show.re.resid = FALSE omits the residual variance", {
  m <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy))
  html <- suppressMessages(tab_model(m, show.re.resid = FALSE)$page.content)
  expect_false(grepl("&sigma;<sup>2</sup>", html, fixed = TRUE))
  expect_false(grepl(sprintf(">%.2f<", stats::sigma(m)^2), html, fixed = TRUE))
  expect_true(grepl("&tau;<sub>00</sub>", html, fixed = TRUE))
  html <- suppressMessages(tab_model(m, show.re.sd = TRUE, show.re.resid = FALSE)$page.content)
  expect_false(grepl("&sigma;", html, fixed = TRUE))
  expect_true(grepl("(SD)", html, fixed = TRUE))
  # default keeps the residual variance
  html <- suppressMessages(tab_model(m)$page.content)
  expect_true(grepl("&sigma;<sup>2</sup>", html, fixed = TRUE))
})
