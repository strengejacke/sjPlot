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
    plot_models(m, m, transform = "abs"),
    "not\\s+monotone"
  )
  expect_no_warning(plot_model(m, transform = "exp"))
  # decreasing transformations reverse the limits, which are put back in order
  expect_no_warning(plot_model(m, transform = "-"))
  p <- plot_model(m, transform = "-")
  expect_true(all(p$data$conf.low <= p$data$conf.high))
  # squaring an interval that lies below zero (function object, as in the issue) is monotone
  tr <- sjPlot:::transform_ci(-3, -5, -2, function(x) x^2)
  expect_identical(unlist(tr), c(estimate = 9, conf.low = 4, conf.high = 25))
})


test_that("transform = power_of_2 on a transformed-outcome interaction model warns (#943)", {
  # data of the issue: lm(sqrt(C50) ~ Treatment * Site) with squaring as transformation
  site <- c(
    2L, 1L, 1L, 1L, 2L, 2L, 1L, 2L, 2L, 2L, 1L, 1L, 1L, 2L, 1L, 2L, 2L, 2L, 1L, 1L, 1L, 2L, 1L, 2L,
    2L, 1L, 2L, 1L, 2L, 1L, 1L, 2L, 2L, 2L, 2L, 1L, 1L, 1L, 2L, 1L, 1L, 2L, 2L, 2L, 2L, 2L, 1L, 1L,
    2L, 2L, 1L, 2L, 1L, 1L, 1L, 1L
  )
  treatment <- c(
    2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L, 3L,
    3L, 3L, 3L, 3L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 4L, 1L, 1L, 1L, 1L, 1L, 1L,
    1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L
  )
  c50 <- c(
    490139.16, 210684.39, 177220.76, 144855.09, 143589.8, 346457.77, 208220.3, 763146.69,
    337140.01, 473545.56, 133118.63, 196323.68, 324372.04, 660669.64, 221500.12, 130437.89,
    228093.44, 64947.98, 98456.18, 108942.34, 258502.64, 38607.72, 60942.2, 276165.47, 193098.77,
    215195.32, 175787.99, 200215.93, 80513, 120383.93, 127098.03, 0, 36507.19, 63337.42, 119012.17,
    136744.03, 243138.58, 237136.15, 143608.63, 196767.02, 72837.34, 37430.74, 180981.63, 21085.3,
    62652.2, 430516.45, 101975.29, 286981.57, 174188.8, 148825.25, 376042.7, 0, 361023.82,
    73044.76, 317343.18, 155962.5
  )
  tab <- data.frame(
    Site = factor(site, labels = c("Alpthal", "Birmensdorf")),
    Treatment = factor(treatment, labels = c("control", "4000_100", "4000_30", "4000_50")),
    C50 = c50
  )
  contrasts(tab$Site) <- "contr.sum"
  contrasts(tab$Treatment) <- "contr.sum"
  tab$Treatment <- relevel(tab$Treatment, ref = "control")
  m <- lm(sqrt(C50) ~ Treatment * Site, data = tab)
  # plot_model() looks up the name of the transformation in the global environment
  assign("power_of_2", function(x) x^2, envir = globalenv())
  on.exit(rm("power_of_2", envir = globalenv()), add = TRUE)
  expect_warning(
    plot_model(m, transform = "power_of_2"),
    "Treatment4000_50:Site1",
    fixed = TRUE
  )
  p <- suppressWarnings(plot_model(m, transform = "power_of_2"))
  # an interval that lies on one side of zero is put in order
  d <- p$data[p$data$term == "Treatment4000_100:Site1", ]
  expect_lt(d$conf.low, d$conf.high)
})


test_that("the standardized intervals of tab_model() are checked as well (#943)", {
  m <- lm(mpg ~ wt, data = mtcars)
  f <- tempfile(fileext = ".html")
  on.exit(unlink(f), add = TRUE)
  # only the standardized intercept has an interval that contains zero
  expect_no_warning(tab_model(m, transform = "abs", file = f))
  expect_warning(
    tab_model(m, transform = "abs", show.std = TRUE, file = f),
    "((Intercept))",
    fixed = TRUE
  )
})


test_that("random effects intervals with a non-monotone transformation warn (#943)", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  expect_warning(
    plot_model(m, type = "re", transform = "abs"),
    "not\\s+monotone"
  )
})


test_that("Stan models warn once for a non-monotone transformation (#943)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("brms")
  skip_if_not_installed("httr2")
  m <- insight::download_model("brms_mixed_1")
  skip_if(is.null(m))
  n <- 0L
  suppressMessages(withCallingHandlers(
    plot_model(m, type = "re", transform = "abs"),
    warning = function(w) {
      if (grepl("not\\s+monotone", conditionMessage(w))) n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  ))
  expect_identical(n, 1L)
})


test_that("transform_ci() names coefficients with non-monotone intervals (#943)", {
  ci_fun <- function() {
    sjPlot:::transform_ci(c(0.03, -3), c(-0.3, -5), c(0.4, -2), function(x) x^2, c("a", "b"))
  }
  expect_warning(ci_fun(), "(a)", fixed = TRUE)
  tr <- suppressWarnings(ci_fun())
  expect_identical(tr$conf.low[2], 4)
  expect_identical(tr$conf.high[2], 25)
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
