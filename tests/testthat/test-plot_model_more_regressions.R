test_that("plot_models() works for nlme::lme when intervals() fails (#602)", {
  skip_if_not_installed("nlme")
  set.seed(5)
  d <- data.frame(g = factor(rep(1:6, each = 4)), x = rnorm(24), z = rnorm(24))
  d$y <- 1 + 0.5 * d$x + rnorm(24)
  m1 <- suppressWarnings(nlme::lme(
    y ~ x + z,
    random = ~ x + z | g,
    data = d,
    control = nlme::lmeControl(returnObject = TRUE, msMaxIter = 200)
  ))
  m2 <- nlme::lme(y ~ x + z, random = ~ 1 | g, data = d)
  skip_if(!inherits(try(nlme::intervals(m1), silent = TRUE), "try-error"), "intervals() does not fail here")
  p <- suppressWarnings(plot_models(m1, m2))
  expect_s3_class(p, "ggplot")
  expected <- unname(c(nlme::fixef(m1)["x"], nlme::fixef(m2)["x"]))
  expect_equal(p$data$estimate[p$data$term == "x"], expected, tolerance = 1e-8)
  expect_false(anyNA(p$data$conf.low))
  expect_false(anyNA(p$data$conf.high))
  fixed <- nlme::intervals(m2, which = "fixed")$fixed
  expect_equal(p$data$conf.low[3:4], unname(fixed[c("x", "z"), "lower"]), tolerance = 1e-4)
})

test_that("group.terms assigns coefficients of a lmer model to groups", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + I(Days^2) + (1 | Subject), data = lme4::sleepstudy)
  p <- plot_model(m, group.terms = c(1, 2), show.intercept = FALSE)
  expect_equal(as.character(p$data$term), c("Days", "I(Days^2)"), tolerance = 1e-8)
  expect_equal(as.character(p$data$group), c("1", "2"), tolerance = 1e-8)
  # the groups get different colors
  expect_length(unique(ggplot2::ggplot_build(p)$data[[2]]$colour), 2)
  # a vector of the wrong length is ignored with a warning
  expect_warning(plot_model(m, group.terms = c(1, 2, 2), show.intercept = FALSE), "group.terms")
})

test_that("plot_model() works for mgcv::bam() with random effect smooths (#675)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("lme4")
  m <- mgcv::bam(
    Reaction ~ Days + s(Subject, bs = "re") + s(Days, Subject, bs = "re"),
    data = lme4::sleepstudy,
    method = "REML"
  )
  p <- suppressWarnings(plot_model(m))
  expect_s3_class(p, "ggplot")
  expect_equal(p$data$estimate[p$data$term == "Days"], unname(stats::coef(m)["Days"]), tolerance = 1e-8)
})

test_that("plot_model() for fixest shows significance stars that match the p-values (#805)", {
  skip_if_not_installed("fixest")
  set.seed(1)
  n <- 400
  d <- data.frame(
    y = rnorm(n), x0 = rnorm(n),
    xtreat = sample.int(4, n, TRUE), FE1 = sample.int(5, n, TRUE), FE2 = sample.int(6, n, TRUE)
  )
  d$y <- d$y + 0.8 * d$x0 + 0.5 * (d$xtreat == 3)
  m <- fixest::feols(y ~ x0 + factor(xtreat) | factor(FE1) + factor(FE2), data = d)
  p <- plot_model(m, show.values = TRUE, show.p = TRUE)
  pv <- unname(fixest::coeftable(m)[, 4])
  expect_equal(p$data$p.value, pv, tolerance = 1e-8)
  expected <- c("", "*", "**", "***")[findInterval(-pv, -c(1, 0.05, 0.01, 0.001))]
  expect_identical(as.character(p$data$p.stars), expected)
  expect_false(all(nzchar(expected)))
  expect_true(any(nzchar(expected)))
})

test_that("plot_model(type = 'int' / 'pred') works for an mmrm three-way interaction (#965)", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  skip_if(
    utils::packageVersion("insight") < "1.7.0.20",
    "insight with the fixes for mmrm models (easystats/insight#1335, #1336) is required"
  )
  # data of the issue
  d <- data.frame(
    PatientId = c("106", "113", "114", "121", "17", "1", "3", "4", "120", "24", "6", "128", "123", "130", "105", "109", "126", "104", "13", "13", "20", "6", "17", "110", "15", "14", "7", "107", "5", "119", "10", "26", "20", "106", "128", "21"),
    Timepoint = factor(c("T2", "T2", "T1", "T2", "T2", "T1", "T2", "T2", "T1", "T1", "T2", "T1", "T1", "T2", "T1", "T1", "T1", "T2", "T1", "T2", "T2", "T1", "T1", "T1", "T2", "T1", "T2", "T1", "T1", "T1", "T2", "T2", "T1", "T1", "T2", "T1")),
    PD = c(5, 5, 5, 6.5, 3.5, 3, 3, 4, 5, 5.5, 3, 5, 5, 5.5, 6.5, 5, 5, 5, 4, 4, 5.5, 4, 3.5, 3, 7.5, 4.5, 3, 4, 3, 4, 8, 3.5, 5.5, 5.5, 5.5, 6.5),
    Method = factor(c("A", "A", "A", "A", "B", "B", "B", "B", "A", "B", "B", "A", "A", "A", "A", "A", "A", "A", "B", "B", "B", "B", "B", "A", "B", "B", "B", "A", "B", "A", "B", "B", "B", "A", "A", "B")),
    PD_Bas = c(5.5, 6, 5.5, 6.5, 5.5, 5.5, 6, 11.5, 5.5, 7.5, 5.5, 5.5, 5.5, 5.5, 7, 6.5, 5.5, 6, 8.5, 8.5, 7.5, 5.5, 5.5, 5, 9.5, 6.5, 7, 8, 7, 4.5, 8, 5.5, 7.5, 5.5, 5.5, 8.5)
  )
  d$PatientId <- factor(d$PatientId)
  m <- mmrm::mmrm(PD ~ Method * Timepoint * PD_Bas + us(Timepoint | PatientId), data = d)
  expect_no_warning(p <- suppressMessages(plot_model(m, type = "int", show.ci = TRUE)))
  expect_type(p, "list")
  expect_true(all(vapply(p, inherits, TRUE, what = "ggplot")))
  expect_no_warning(p2 <- suppressMessages(plot_model(m, type = "pred", terms = c("Timepoint", "PD_Bas"))))
  expect_s3_class(p2, "ggplot")
  expect_false(anyNA(p2$data$predicted))
  expect_equal(sort(unique(as.numeric(p2$data$x))), c(1, 2))
  # predictions at the mean of PD_Bas and the reference level of Method equal the linear predictor
  p3 <- suppressMessages(plot_model(m, type = "pred", terms = "Timepoint"))
  b <- stats::coef(m)
  bas <- mean(d$PD_Bas)
  eta <- b["(Intercept)"] + b["PD_Bas"] * bas + c(0, b["TimepointT2"] + b["TimepointT2:PD_Bas"] * bas)
  expect_equal(p3$data$predicted, unname(eta), tolerance = 1e-6)
})

test_that("plot_model() shows the coefficients of both components of a zero-inflated brms model (#782)", {
  skip_on_cran()
  skip_if_offline()
  skip_if_not_installed("brms")
  m <- suppressWarnings(insight::download_model("brms_zi_3"))
  skip_if(is.null(m), "model not available")
  draws <- as.data.frame(brms::as_draws_df(m))
  p <- plot_model(m)
  expect_equal(sort(as.character(p$data$term)), c("camper", "camper", "child", "child"))
  expected <- exp(c(
    stats::median(draws$b_child), stats::median(draws$b_camper),
    stats::median(draws$b_zi_child), stats::median(draws$b_zi_camper)
  ))
  expect_equal(p$data$estimate, expected, tolerance = 1e-3)
})
