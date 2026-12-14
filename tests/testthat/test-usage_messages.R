test_that("plot_model() warns if unnamed axis.labels do not fit the coefficients (#984)", {
  m <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  expect_warning(
    plot_model(m, axis.labels = c("a", "b", "c", "d")),
    "`axis.labels` has 4 elements, but 3 coefficients",
    fixed = TRUE
  )
  expect_warning(
    plot_model(m, axis.labels = c("a", "b")),
    "`axis.labels` has 2 elements, but 3 coefficients",
    fixed = TRUE
  )
  expect_no_warning(plot_model(m, axis.labels = c("a", "b", "c")))
  expect_no_warning(plot_model(m, axis.labels = c(wt = "Weight", hp = "Power", qsec = "Time")))
})


test_that("plot_model() gives informative errors for MuMIn model averages (#803)", {
  skip_if_not_installed("MuMIn")
  # MuMIn evaluates its own functions in the calling environment
  suppressWarnings(attachNamespace("MuMIn"))
  on.exit(detach("package:MuMIn", unload = FALSE), add = TRUE)
  old <- options(na.action = "na.fail")
  on.exit(options(old), add = TRUE)
  m <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  d <- MuMIn::dredge(m)
  avg <- MuMIn::model.avg(d, subset = delta < 4)
  expect_error(plot_model(avg), "fit = TRUE", fixed = TRUE)
  avg_fit <- MuMIn::model.avg(d, subset = delta < 4, fit = TRUE)
  expect_error(plot_model(avg_fit, type = "eff", terms = "wt"), "not supported for model averages", fixed = TRUE)
  expect_s3_class(plot_model(avg_fit, type = "est"), "ggplot")
})


test_that("tab_model() explains failing Satterthwaite df of changed data (#742)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  data_742 <- lme4::sleepstudy
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = data_742)
  expect_s3_class(
    tab_model(m, df.method = "satterthwaite", file = tempfile(fileext = ".html")),
    "sjTable"
  )
  data_742 <- data.frame(x = 1)
  expect_error(
    tab_model(m, df.method = "satterthwaite", file = tempfile(fileext = ".html")),
    "refits the model from its call",
    fixed = TRUE
  )
  expect_error(
    plot_model(m, p.val = "satterthwaite"),
    "p.val\\s+=\\s+\"wald\"",
    perl = TRUE
  )
})


test_that("transformations that make intervals wrong give a warning (#943)", {
  set.seed(3)
  d <- data.frame(x = rnorm(30))
  d$y <- 0.03 * d$x + rnorm(30)
  m <- lm(y ~ x, data = d)
  expect_warning(
    plot_model(m, transform = "abs"),
    "not\\s+monotone\\s+over\\s+the\\s+confidence\\s+interval"
  )
  expect_warning(
    tab_model(m, transform = "abs", file = tempfile(fileext = ".html")),
    "((Intercept), x)",
    fixed = TRUE
  )
  expect_warning(
    tab_model(m, transform = "abs", show.std = TRUE, file = tempfile(fileext = ".html")),
    "not\\s+monotone"
  )
  expect_warning(
    plot_models(m, m, transform = "abs"),
    "not\\s+monotone"
  )
  expect_no_warning(plot_model(m, transform = "exp"))
  # decreasing transformations reverse the limits, which are put back in order
  expect_no_warning(p <- plot_model(m, transform = "-"))
  expect_true(all(p$data$conf.low <= p$data$conf.high))
  # squaring an interval that lies below zero (function object, as in the issue) is monotone
  tr <- sjPlot:::transform_ci(-3, -5, -2, function(x) x^2)
  expect_equal(unlist(tr), c(estimate = 9, conf.low = 4, conf.high = 25))
})


test_that("transform_ci() names coefficients with non-monotone intervals (#943)", {
  expect_warning(
    tr <- sjPlot:::transform_ci(c(0.03, -3), c(-0.3, -5), c(0.4, -2), function(x) x^2, c("a", "b")),
    "(a)",
    fixed = TRUE
  )
  expect_equal(tr$conf.low[2], 4)
  expect_equal(tr$conf.high[2], 25)
})


test_that("tab_*() tables write `file` when they are knitted (#941)", {
  skip_if_not_installed("knitr")
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f), add = TRUE)
  out <- knitr::knit_print(tab_df(head(mtcars), file = f))
  expect_true(file.exists(f))
  expect_match(paste(readLines(f), collapse = "\n"), "<table", fixed = TRUE)
  expect_s3_class(out, "knit_asis")
})
