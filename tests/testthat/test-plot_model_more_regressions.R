test_that("plot_models() works for nlme::lme when intervals() fails (#602)", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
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

test_that("plot_model(type = 're') plots the random effect smooths of gam() and bam() models (#675)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("lme4")
  data <- lme4::sleepstudy
  for (fit in list(mgcv::bam, mgcv::gam)) {
    m <- fit(
      Reaction ~ Days + s(Subject, bs = "re") + s(Days, Subject, bs = "re"),
      data = data,
      method = "REML"
    )
    p <- suppressWarnings(plot_model(m, type = "re"))
    expect_s3_class(p, "ggplot")
    d <- p$data
    b <- stats::coef(m)
    se <- sqrt(diag(stats::vcov(m)))
    # one row per subject and random effect; estimates are the smooth coefficients
    expect_identical(nrow(d), 36L)
    expect_equal(d$estimate[d$facet == "Subject (Intercept)"], unname(b[3:20]), tolerance = 1e-8)
    expect_equal(d$estimate[d$facet == "Days"], unname(b[21:38]), tolerance = 1e-8)
    expect_equal(d$conf.high[d$facet == "Days"], unname(b[21:38] + stats::qnorm(0.975) * se[21:38]), tolerance = 1e-8)
  }
  # the conditional modes agree with lme4
  m <- mgcv::bam(Reaction ~ Days + s(Subject, bs = "re") + s(Days, Subject, bs = "re"), data = data, method = "REML")
  d <- suppressWarnings(plot_model(m, type = "re"))$data
  re <- lme4::ranef(lme4::lmer(Reaction ~ Days + (Days | Subject), data = data))$Subject
  expect_gt(stats::cor(d$estimate[d$facet == "Subject (Intercept)"], re[["(Intercept)"]]), 0.99)
  # models without random effect smooths give an error
  expect_error(plot_model(mgcv::gam(Reaction ~ s(Days), data = data), type = "re"), "random effect smooths")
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

# data of the issue strengejacke/sjPlot#965
mmrm_issue_data <- function() {
  patient <- c(
    "106", "113", "114", "121", "17", "1", "3", "4", "120", "24", "6", "128", "123", "130", "105",
    "109", "126", "104", "13", "13", "20", "6", "17", "110", "15", "14", "7", "107", "5", "119",
    "10", "26", "20", "106", "128", "21"
  )
  timepoint <- c(
    "T2", "T2", "T1", "T2", "T2", "T1", "T2", "T2", "T1", "T1", "T2", "T1", "T1", "T2", "T1", "T1",
    "T1", "T2", "T1", "T2", "T2", "T1", "T1", "T1", "T2", "T1", "T2", "T1", "T1", "T1", "T2", "T2",
    "T1", "T1", "T2", "T1"
  )
  pd <- c(
    5, 5, 5, 6.5, 3.5, 3, 3, 4, 5, 5.5, 3, 5, 5, 5.5, 6.5, 5, 5, 5, 4, 4, 5.5, 4, 3.5, 3, 7.5, 4.5,
    3, 4, 3, 4, 8, 3.5, 5.5, 5.5, 5.5, 6.5
  )
  method <- c(
    "A", "A", "A", "A", "B", "B", "B", "B", "A", "B", "B", "A", "A", "A", "A", "A", "A", "A", "B",
    "B", "B", "B", "B", "A", "B", "B", "B", "A", "B", "A", "B", "B", "B", "A", "A", "B"
  )
  pd_bas <- c(
    5.5, 6, 5.5, 6.5, 5.5, 5.5, 6, 11.5, 5.5, 7.5, 5.5, 5.5, 5.5, 5.5, 7, 6.5, 5.5, 6, 8.5, 8.5,
    7.5, 5.5, 5.5, 5, 9.5, 6.5, 7, 8, 7, 4.5, 8, 5.5, 7.5, 5.5, 5.5, 8.5
  )
  d <- data.frame(
    PatientId = patient,
    Timepoint = factor(timepoint),
    PD = pd,
    Method = factor(method),
    PD_Bas = pd_bas
  )

  d$PatientId <- factor(d$PatientId)
  d
}

test_that("plot_model(type = 'int' / 'pred') works for an mmrm three-way interaction (#965)", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  skip_if(
    utils::packageVersion("insight") < "1.7.0.20",
    "insight with the fixes for mmrm models (easystats/insight#1335, #1336) is required"
  )
  d <- mmrm_issue_data()
  m <- mmrm::mmrm(PD ~ Method * Timepoint * PD_Bas + us(Timepoint | PatientId), data = d)
  # ggeffects 2.4.0 on R-devel warns "object length is not a multiple of subscript length" in
  # .compact_list() (`[.ggeffects` gets a per-column index). Fixed in ggeffects master (#696), not released.
  # Only the warning reported in #965 is checked here.
  expect_no_warning(
    suppressMessages(plot_model(m, type = "int", show.ci = TRUE)),
    message = "invalid factor level"
  )
  p <- suppressMessages(plot_model(m, type = "int", show.ci = TRUE))
  expect_type(p, "list")
  expect_true(all(vapply(p, inherits, TRUE, what = "ggplot")))
  expect_no_warning(
    suppressMessages(plot_model(m, type = "pred", terms = c("Timepoint", "PD_Bas"))),
    message = "invalid factor level"
  )
  p2 <- suppressMessages(plot_model(m, type = "pred", terms = c("Timepoint", "PD_Bas")))
  expect_s3_class(p2, "ggplot")
  expect_false(anyNA(p2$data$predicted))
  expect_identical(sort(unique(as.numeric(p2$data$x))), c(1, 2))
  # predictions at the mean of PD_Bas and the reference level of Method equal the linear predictor
  p3 <- suppressMessages(plot_model(m, type = "pred", terms = "Timepoint"))
  b <- stats::coef(m)
  bas <- mean(d$PD_Bas)
  eta <- b["(Intercept)"] + b["PD_Bas"] * bas + c(0, b["TimepointT2"] + b["TimepointT2:PD_Bas"] * bas)
  expect_equal(p3$data$predicted, unname(eta), tolerance = 1e-6)
})

test_that("terms and rm.terms select a zero-inflation coefficient with the zi_ prefix (#782)", {
  skip_if_not_installed("glmmTMB")
  m <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ mined * spp,
    ziformula = ~ mined * spp,
    family = poisson,
    data = glmmTMB::Salamanders
  ))
  dat <- function(...) {
    p <- suppressMessages(plot_model(m, ...))
    paste(p$data$wrap.facet, p$data$term)
  }
  # a name without prefix keeps selecting both components
  expect_identical(
    sort(dat(terms = "minedno:sppPR")),
    sort(c("conditional minedno:sppPR", "zero_inflated minedno:sppPR"))
  )
  # with a prefixed entry, plain entries select conditional coefficients only
  expect_identical(
    sort(dat(terms = c("minedno", "zi_minedno:sppPR"))),
    sort(c("conditional minedno", "zero_inflated minedno:sppPR"))
  )
  expect_identical(dat(terms = "zi_sppPR"), "zero_inflated sppPR")
  # rm.terms removes only the prefixed component
  kept <- dat(rm.terms = "zi_minedno:sppPR")
  expect_true("conditional minedno:sppPR" %in% kept)
  expect_false("zero_inflated minedno:sppPR" %in% kept)
  expect_true("zero_inflated minedno:sppDM" %in% kept)
  expect_false(any(grepl("minedno:sppPR", dat(rm.terms = "minedno:sppPR"), fixed = TRUE)))
})

test_that("terms with the zi_ prefix work for a zero-inflated brms model (#782)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("brms")
  skip_if_not_installed("httr2")
  m <- insight::download_model("brms_zi_1")
  skip_if(is.null(m))
  p <- suppressMessages(plot_model(m, terms = c("child", "zi_camper")))
  expect_identical(
    paste(p$data$wrap.facet, p$data$term),
    c("Conditional Model child", "Zero-Inflated Model camper")
  )
  est <- brms::fixef(m)
  expect_equal(
    p$data$estimate,
    unname(exp(c(est["child", "Estimate"], est["zi_camper", "Estimate"]))),
    tolerance = 0.05
  )
})

test_that("plot_model(type = 'int') works for gls() with varIdent() weights (#965)", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- mmrm_issue_data()
  m <- nlme::gls(
    PD ~ Method * Timepoint * PD_Bas,
    data = d,
    correlation = nlme::corSymm(form = ~ as.numeric(Timepoint) | PatientId),
    weights = nlme::varIdent(form = ~ 1 | Timepoint),
    method = "REML"
  )
  # ggeffects needs the fix for factor-valued variance strata (strengejacke/ggeffects#742)
  skip_if(
    inherits(try(ggeffects::ggpredict(m, c("Method", "Timepoint")), silent = TRUE), "try-error"),
    "installed ggeffects fails for gls() models with varIdent() weights"
  )
  p <- suppressMessages(plot_model(m, type = "int", show.ci = TRUE))
  expect_type(p, "list")
  expect_true(all(vapply(p, inherits, TRUE, what = "ggplot")))
  # prediction for Method = A, Timepoint = T1 at the mean of PD_Bas equals the linear predictor
  b <- stats::coef(m)
  p2 <- suppressMessages(plot_model(m, type = "pred", terms = "Timepoint"))
  eta <- b["(Intercept)"] + b["PD_Bas"] * mean(d$PD_Bas) +
    c(0, b["TimepointT2"] + b["TimepointT2:PD_Bas"] * mean(d$PD_Bas))
  expect_equal(p2$data$predicted, unname(eta), tolerance = 1e-6)
})
