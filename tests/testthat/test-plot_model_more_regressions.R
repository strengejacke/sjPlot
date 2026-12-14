layer_params <- function(p) {
  lapply(p$layers, function(l) l$aes_params)
}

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

test_that("group.terms assigns coefficients of a lmer model to groups (#370)", {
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

test_that("plot_model(type = 'pred') works for gamlss models (#796)", {
  skip_on_cran()
  skip_if_not_installed("gamlss")
  suppressMessages(library(gamlss))
  set.seed(3)
  d <- data.frame(x = runif(200), g = factor(sample(letters[1:2], 200, TRUE)))
  d$y <- stats::plogis(-0.5 + d$x + rnorm(200, 0, 0.3))
  d$y[sample.int(200, 20)] <- 0
  # gamlss re-evaluates the data from the model call in the global environment
  assign(".sjplot_gamlss_data", d, envir = globalenv())
  on.exit(rm(".sjplot_gamlss_data", envir = globalenv()), add = TRUE)
  m <- gamlss::gamlss(y ~ x + g, family = BEZI, data = .sjplot_gamlss_data, trace = FALSE)
  p <- suppressWarnings(plot_model(m, type = "pred", terms = "x"))
  expect_s3_class(p, "ggplot")
  eta <- stats::coef(m)["(Intercept)"] + stats::coef(m)["x"] * p$data$x + stats::coef(m)["gb"] * 0.5
  expect_equal(range(p$data$predicted), range(stats::plogis(eta)), tolerance = 0.2)
  expect_false(anyNA(p$data$predicted))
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

test_that("rates are predicted with a fixed exposure in the offset (#828)", {
  set.seed(4)
  d <- data.frame(x = rnorm(100), expo = runif(100, 1, 10))
  d$cnt <- rpois(100, d$expo * exp(0.3 + 0.4 * d$x))
  m <- stats::glm(cnt ~ x + offset(log(expo)), family = poisson, data = d)
  p1 <- plot_model(m, type = "pred", terms = "x [0]", condition = c(expo = 1))
  expect_equal(p1$data$predicted, unname(exp(stats::coef(m)[1])), tolerance = 1e-8)
  p5 <- plot_model(m, type = "pred", terms = "x [0]", condition = c(expo = 5))
  expect_equal(p5$data$predicted, 5 * unname(exp(stats::coef(m)[1])), tolerance = 1e-8)
})

test_that("confidence intervals of a geeglm model with log response are back-transformed (#835)", {
  skip_if_not_installed("geepack")
  set.seed(2)
  d <- data.frame(id = factor(rep(1:20, each = 3)), g = factor(sample(c("a", "b"), 60, TRUE)), z = rnorm(60))
  d$tt <- exp(1 + 0.5 * (d$g == "b") + 0.2 * d$z + rnorm(60, 0, 0.3))
  m <- geepack::geeglm(log(tt) ~ g + z, data = d, id = id, corstr = "exchangeable")
  p <- suppressMessages(plot_model(m, type = "pred", terms = c("z", "g")))
  dat <- p$data
  expect_true(all(dat$conf.low > 0))
  expect_true(all(dat$conf.low < dat$predicted & dat$predicted < dat$conf.high))
  # symmetric on the log scale, so the interval was back-transformed with exp()
  expect_equal(log(dat$predicted) - log(dat$conf.low), log(dat$conf.high) - log(dat$predicted), tolerance = 1e-8)
  b <- stats::coef(m)
  a <- dat[dat$group == "a", ]
  expect_equal(a$predicted, unname(exp(b["(Intercept)"] + b["z"] * a$x)), tolerance = 1e-8)
})

test_that("color is applied to line and ribbon of marginal effects plots (#839)", {
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(mpg ~ cyl + (1 | carb), data = datasets::mtcars)
  p <- plot_model(fit, type = "pred", terms = "cyl", color = "red")
  built <- ggplot2::ggplot_build(p)$data
  cols <- unlist(lapply(built, function(x) c(x$colour, x$fill)))
  expect_true("red" %in% cols)
  expect_false(any(cols %in% c("#F8766D", "#00BFC4")))
  expect_true(any(vapply(layer_params(p), function(x) identical(x$colour, "red") || identical(x$fill, "red"), TRUE)))
})

test_that("plot_model() back-transforms a log(y + c) response (#967)", {
  skip_if_not_installed("lme4")
  set.seed(10)
  n <- 120
  d <- data.frame(id = factor(rep(1:20, each = 6)), g = factor(rep(c("a", "b", "c"), 40)))
  d$y <- exp(0.5 + 0.4 * (d$g == "b") - 0.3 * (d$g == "c") + rnorm(20)[d$id] * 0.3 + rnorm(n, 0, 0.3)) - 0.4
  d$ly <- log(d$y + 5)
  m_formula <- lme4::lmer(log(y + 5) ~ g + (1 | id), data = d)
  m_column <- lme4::lmer(ly ~ g + (1 | id), data = d)
  d5 <- transform(d, y = y + 5)
  m_shifted <- lme4::lmer(log(y) ~ g + (1 | id), data = d5)
  lp <- function(m) unname(lme4::fixef(m)[1] + c(0, lme4::fixef(m)[2:3]))
  pred <- function(m) suppressMessages(plot_model(m, type = "pred", terms = "g"))$data$predicted
  expect_equal(pred(m_formula), exp(lp(m_formula)) - 5, tolerance = 1e-8)
  expect_equal(pred(m_shifted), exp(lp(m_shifted)), tolerance = 1e-8)
  # a transformed column cannot be detected: predictions stay on the log scale
  expect_equal(pred(m_column), lp(m_column), tolerance = 1e-8)
  # the same model, back-transformed, gives the same values on the original scale
  expect_equal(pred(m_formula), pred(m_shifted) - 5, tolerance = 1e-8)
})

test_that("plot_model(type = 'int' / 'pred') works for mmrm three-way interactions (#965)", {
  skip_on_cran()
  skip_if_not_installed("mmrm")
  skip_if(
    utils::packageVersion("insight") < "1.7.0.20",
    "insight with the fixes for mmrm models (easystats/insight#1335, #1336) is required"
  )
  m <- mmrm::mmrm(FEV1 ~ ARMCD * AVISIT * FEV1_BL + us(AVISIT | USUBJID), data = mmrm::fev_data)
  p <- suppressMessages(suppressWarnings(plot_model(m, type = "int")))
  expect_type(p, "list")
  expect_length(p, 4)
  expect_true(all(vapply(p, inherits, TRUE, what = "ggplot")))
  p2 <- suppressMessages(suppressWarnings(
    plot_model(m, type = "pred", terms = c("AVISIT", "FEV1_BL", "ARMCD"))
  ))
  expect_s3_class(p2, "ggplot")
  expect_false(anyNA(p2$data$predicted))
  # 4 visits, 3 values of FEV1_BL and 2 arms
  expect_equal(nrow(p2$data), 4 * 3 * 2, tolerance = 1e-8)
  expect_setequal(as.character(unique(p2$data$facet)), levels(mmrm::fev_data$ARMCD))
})

test_that("plot_model() selects interaction terms of both components of a zero-inflated brms model (#782)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_installed("cmdstanr")
  cmdstan_version <- getNamespace("cmdstanr")$cmdstan_version
  skip_if(is.null(tryCatch(cmdstan_version(error_on_NA = FALSE), error = function(e) NULL)), "no CmdStan")
  set.seed(1)
  n <- 150
  d <- data.frame(
    brand = factor(sample(c("x", "y", "z"), n, TRUE)),
    src = factor(sample(c("p", "q"), n, TRUE))
  )
  d$cnt <- rpois(n, 2) * rbinom(n, 1, 0.7)
  m <- suppressMessages(suppressWarnings(brms::brm(
    brms::bf(cnt ~ brand * src, zi ~ brand * src),
    data = d, family = brms::zero_inflated_poisson(),
    backend = "cmdstanr", chains = 2, iter = 600, refresh = 0, silent = 2, seed = 1
  )))
  draws <- as.data.frame(brms::as_draws_df(m))
  p <- plot_model(m)
  expect_equal(sum(p$data$term == "brandy:srcq"), 2, tolerance = 1e-8)
  expect_equal(sum(p$data$term == "srcq"), 2, tolerance = 1e-8)
  expected <- exp(c(
    stats::median(draws[["b_brandy:srcq"]]), stats::median(draws[["b_zi_brandy:srcq"]])
  ))
  expect_equal(p$data$estimate[p$data$term == "brandy:srcq"], expected, tolerance = 1e-3)
  p2 <- plot_model(m, terms = "brandy:srcq")
  expect_equal(as.character(p2$data$term), c("brandy:srcq", "brandy:srcq"), tolerance = 1e-8)
})
