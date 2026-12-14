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
  assign("data_742", lme4::sleepstudy, envir = globalenv())
  on.exit(rm("data_742", envir = globalenv()), add = TRUE)
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = data_742)
  expect_s3_class(
    tab_model(m, df.method = "satterthwaite", file = tempfile(fileext = ".html")),
    "sjTable"
  )
  assign("data_742", data.frame(x = 1), envir = globalenv())
  expect_error(
    tab_model(m, df.method = "satterthwaite", file = tempfile(fileext = ".html")),
    "refits the model from its call",
    fixed = TRUE
  )
})


test_that("a transformation that swaps confidence limits gives a warning (#943)", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  expect_warning(
    plot_model(m, transform = "abs"),
    "swapped\\s+the\\s+confidence\\s+limits"
  )
  expect_warning(
    tab_model(m, transform = "abs", file = tempfile(fileext = ".html")),
    "swapped\\s+the\\s+confidence\\s+limits"
  )
  expect_warning(
    plot_models(m, m, transform = "abs"),
    "swapped\\s+the\\s+confidence\\s+limits"
  )
  expect_no_warning(plot_model(m, transform = "exp"))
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
