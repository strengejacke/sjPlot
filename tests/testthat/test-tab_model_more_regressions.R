tab_rows <- function(tab) {
  rows <- strsplit(tab$page.content, "</tr>", fixed = TRUE)[[1]]
  rows <- rows[grepl("tdata firsttablecol", rows, fixed = TRUE)]
  out <- lapply(rows, function(r) {
    x <- regmatches(r, gregexpr("<td[^>]*>.*?</td>", r, perl = TRUE))[[1]]
    x <- gsub("<[^>]+>", "", x)
    x <- gsub("&nbsp;&ndash;&nbsp;", " to ", x, fixed = TRUE)
    x <- gsub("&lt;", "<", x, fixed = TRUE)
    x <- gsub("\u2212", "-", x, fixed = TRUE)
    gsub("&#45;", "-", x, fixed = TRUE)
  })
  names(out) <- vapply(out, `[`, character(1), 1)
  out
}

summary_cell <- function(tab, label) {
  rows <- strsplit(tab$page.content, "</tr>", fixed = TRUE)[[1]]
  hit <- rows[grepl(paste0(">", label, "</td>"), rows, fixed = TRUE)]
  x <- gsub("<[^>]+>", "", regmatches(hit, gregexpr("<td[^>]*>.*?</td>", hit, perl = TRUE))[[1]])
  x[2]
}

fmt_ci <- function(lo, hi, digits = 2) {
  sprintf("%s to %s", formatC(lo, digits, format = "f"), formatC(hi, digits, format = "f"))
}

test_that("tab_model(bootstrap = TRUE) works for lmer (#812)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  set.seed(123)
  tab <- suppressMessages(suppressWarnings(tab_model(m, bootstrap = TRUE, iterations = 50)))
  rows <- tab_rows(tab)
  expect_named(rows, c("(Intercept)", "Days"))
  est <- as.numeric(vapply(rows, `[`, character(1), 2))
  expect_equal(est, unname(lme4::fixef(m)), tolerance = 0.05)
  ci <- lapply(strsplit(vapply(rows, `[`, character(1), 3), " to ", fixed = TRUE), as.numeric)
  for (i in seq_along(ci)) {
    expect_lt(ci[[i]][1], est[i])
    expect_lt(est[i], ci[[i]][2])
  }
})

test_that("tab_model() works for nlme::lme when intervals() fails (#602)", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  set.seed(5)
  d <- data.frame(g = factor(rep(1:6, each = 4)), x = rnorm(24), z = rnorm(24))
  d$y <- 1 + 0.5 * d$x + rnorm(24)
  m <- suppressWarnings(nlme::lme(
    y ~ x + z,
    random = ~ x + z | g,
    data = d,
    control = nlme::lmeControl(returnObject = TRUE, msMaxIter = 200)
  ))
  m2 <- nlme::lme(y ~ x + z, random = ~ 1 | g, data = d)
  skip_if(!inherits(try(nlme::intervals(m), silent = TRUE), "try-error"), "intervals() does not fail here")
  tab <- suppressWarnings(tab_model(m, m2))
  rows <- tab_rows(tab)
  expect_true(all(c("x", "z") %in% names(rows)))
  expect_equal(as.numeric(rows[["x"]][2]), round(unname(nlme::fixef(m)["x"]), 2), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["x"]][5]), round(unname(nlme::fixef(m2)["x"]), 2), tolerance = 1e-8)
})

test_that("tab_model() works for mgcv::bam() with random effect smooths (#675)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("lme4")
  d <- lme4::sleepstudy
  m <- mgcv::bam(
    Reaction ~ Days + s(Subject, bs = "re") + s(Days, Subject, bs = "re"),
    data = d,
    method = "REML"
  )
  tab <- suppressWarnings(tab_model(m))
  rows <- tab_rows(tab)
  expect_true(all(c("(Intercept)", "Days") %in% names(rows)))
  expect_equal(as.numeric(rows[["Days"]][2]), round(unname(stats::coef(m)["Days"]), 2), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["(Intercept)"]][2]), round(unname(stats::coef(m)["(Intercept)"]), 2), tolerance = 1e-8)
})

test_that("tab_model(show.re.var = TRUE) does not refit a Gaussian lmer (#697)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  calls <- 0
  suppressMessages(trace(stats::update, tracer = quote(calls <<- calls + 1), print = FALSE))
  on.exit(suppressMessages(untrace(stats::update)))
  tab <- suppressMessages(tab_model(m, show.re.var = TRUE))
  expect_identical(calls, 0)
  expect_match(tab$page.content, "Random Effects", fixed = TRUE)
  expect_match(tab$page.content, "ICC", fixed = TRUE)
})

test_that("tab_model() works for gamlss with a zero-inflated beta family (#796)", {
  skip_on_cran()
  skip_if_not_installed("gamlss")
  suppressMessages(library(gamlss))
  set.seed(3)
  d <- data.frame(x = runif(200), g = factor(sample(letters[1:2], 200, TRUE)))
  d$y <- stats::plogis(-0.5 + d$x + rnorm(200, 0, 0.3))
  d$y[sample.int(200, 20)] <- 0
  m <- gamlss::gamlss(y ~ x + g, family = BEZI, data = d, trace = FALSE)
  tab <- suppressWarnings(tab_model(m))
  rows <- tab_rows(tab)
  expect_true(all(c("(Intercept)", "x") %in% names(rows)))
  b <- stats::coef(m)
  expect_equal(as.numeric(rows[["x"]][2]), round(unname(exp(b["x"])), 2), tolerance = 1e-8)
  expect_equal(as.numeric(rows[[3]][2]), round(unname(exp(b["gb"])), 2), tolerance = 1e-8)
  # formula of the issue: smooth term pb(x)
  m2 <- gamlss::gamlss(y ~ pb(x), family = BEZI, data = d, trace = FALSE)
  tab2 <- suppressWarnings(tab_model(m2))
  rows2 <- tab_rows(tab2)
  expect_equal(
    as.numeric(rows2[["(Intercept)"]][2]), round(unname(exp(stats::coef(m2)["(Intercept)"])), 2),
    tolerance = 1e-8
  )
  expect_equal(
    as.numeric(rows2[["x"]][2]), round(unname(exp(stats::coef(m2)["pb(x)"])), 2),
    tolerance = 1e-8
  )
})

test_that("tab_model() for coxph matches summary(): estimates, CI and p (#850, #861)", {
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$w <- ifelse(lung$ph.ecog %in% 0:1, 0.5, 1)
  lung$cl <- rep_len(1:57, nrow(lung))
  models <- list(
    plain = survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung),
    robust = survival::coxph(survival::Surv(time, status) ~ age + sex + cluster(cl), data = lung),
    weighted = survival::coxph(survival::Surv(time, status) ~ age + sex, data = lung, weights = w)
  )
  for (nm in names(models)) {
    m <- models[[nm]]
    s <- summary(m)
    rows <- tab_rows(suppressWarnings(tab_model(m)))
    for (term in c("age", "sex")) {
      info <- paste(nm, term)
      expect_equal(as.numeric(rows[[term]][2]), round(s$coefficients[term, "exp(coef)"], 2), info = info)
      ci <- fmt_ci(s$conf.int[term, "lower .95"], s$conf.int[term, "upper .95"])
      expect_identical(rows[[term]][3], ci, info = info)
      p <- s$coefficients[term, "Pr(>|z|)"]
      expect_equal(as.numeric(sub("^<", "", rows[[term]][4])), max(round(p, 3), 0.001), info = info)
    }
  }
})

test_that("tab_model() shows AIC and AICc of forecast::Arima (#889)", {
  skip_if_not_installed("forecast")
  fit <- forecast::Arima(datasets::lh, order = c(1, 0, 0))
  tab <- suppressWarnings(tab_model(fit, show.aic = TRUE, show.aicc = TRUE))
  expect_equal(as.numeric(summary_cell(tab, "AIC")), round(stats::AIC(fit), 3), tolerance = 1e-8)
  # performance before 0.20.0.2 miscounts the parameters in performance_aicc() of Arima models
  skip_if_not_installed("performance", minimum_version = "0.20.0.2")
  expect_equal(as.numeric(summary_cell(tab, "AICc")), round(fit$aicc, 3), tolerance = 1e-8)
})

test_that("tab_model() shows random effects for spaMM models (#969)", {
  skip_on_cran()
  skip_if_not_installed("spaMM")
  skip_if_not_installed("lme4")
  skip_if(
    utils::packageVersion("insight") < "1.7.0.30",
    "insight with get_variance() for spaMM models (easystats/insight#1384) is required"
  )
  m <- spaMM::fitme(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  tab <- suppressMessages(suppressWarnings(tab_model(m)))
  expect_match(tab$page.content, "Random Effects", fixed = TRUE)
  expect_match(tab$page.content, "ICC", fixed = TRUE)
  expect_match(tab$page.content, "&tau;<sub>00</sub>", fixed = TRUE)
  # gamma distributed random effects, as in the issue
  set.seed(1)
  d <- data.frame(g = factor(rep(1:30, each = 8)), x = rnorm(240))
  d$y <- rpois(240, exp(0.3 + 0.4 * d$x + log(stats::rgamma(30, shape = 4, rate = 4))[d$g]))
  m2 <- spaMM::fitme(y ~ x + (1 | g), family = poisson(), rand.family = Gamma(log), data = d)
  tab2 <- suppressMessages(suppressWarnings(tab_model(m2)))
  expect_match(tab2$page.content, "Random Effects", fixed = TRUE)
  expect_match(tab2$page.content, "&tau;<sub>00</sub>", fixed = TRUE)
})

test_that("tab_model() lists main effects and interactions of a mixed brms model (#646)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  skip_if_offline()
  m <- suppressWarnings(insight::download_model("brms_mixed_8"))
  skip_if(is.null(m), "model not available")
  draws <- as.data.frame(brms::as_draws_df(m))
  # R2, ICC and random effect variances would refit a null model with Stan
  rows <- tab_rows(tab_model(m, show.icc = FALSE, show.r2 = FALSE, show.re.var = FALSE))
  # the label of the factor level is "Trt: Trt1" or "Trt: Trt 1", depending on the insight version
  names(rows) <- sub("^Trt: Trt 1$", "Trt: Trt1", names(rows))
  expect_true(all(c("Intercept", "Age", "Base", "Trt: Trt1", "Base:Trt1") %in% names(rows)))
  expect_false(anyDuplicated(names(rows)) > 0)
  pars <- c("b_Intercept", "b_Age", "b_Base", "b_Trt1", "b_Base:Trt1")
  est <- exp(vapply(pars, function(p) stats::median(draws[[p]]), numeric(1)))
  shown <- as.numeric(vapply(rows[c("Intercept", "Age", "Base", "Trt: Trt1", "Base:Trt1")], `[`, character(1), 2))
  expect_equal(shown, unname(round(est, 2)), tolerance = 1e-8)
})

test_that("tab_model() lists interactions of a brms model with mo() terms (#646)", {
  skip_on_cran()
  # fits a Stan model (compilation and sampling take 100 s or more): opt in with SJPLOT_TEST_STAN=true
  skip_if_not(identical(Sys.getenv("SJPLOT_TEST_STAN"), "true"), "SJPLOT_TEST_STAN is not set to true")
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if_not_installed("cmdstanr")
  skip_if(
    is.null(getExportedValue("cmdstanr", "cmdstan_version")(error_on_NA = FALSE)),
    "CmdStan is not installed"
  )
  # model of the issue: monotonic predictor, interactions, correlated random slopes
  set.seed(2)
  n <- 200
  d <- data.frame(
    id = factor(sample(1:10, n, TRUE)),
    var1 = stats::rnorm(n),
    var2 = factor(sample(1:4, n, TRUE), ordered = TRUE),
    var4 = factor(sample(c("a", "b"), n, TRUE)),
    var5 = stats::rnorm(n)
  )
  d$y <- 1 + 0.3 * d$var1 + 0.2 * as.integer(d$var2) + 0.3 * (d$var4 == "b") + stats::rnorm(n)
  mo <- brms::mo
  m <- suppressWarnings(brms::brm(
    y ~ (var1 + mo(var2)) * (var4 + var5) + ((var1 + mo(var2)) * (var4 + var5) | id),
    data = d, backend = "cmdstanr", chains = 2, iter = 400, refresh = 0, seed = 1, silent = 2,
    control = list(adapt_delta = 0.9)
  ))
  rows <- tab_rows(tab_model(m, show.icc = FALSE, show.r2 = FALSE, show.re.var = FALSE))
  expect_false(anyDuplicated(names(rows)) > 0)
  expect_true(all(c("var1", "var4: b", "var5", "var1:var4b", "var1:var5", "var2:var4b", "var2:var5") %in% names(rows)))
  draws <- as.data.frame(brms::as_draws_df(m))
  pars <- c("b_var1:var4b", "b_var1:var5", "bsp_movar2:var4b", "bsp_movar2:var5")
  shown <- as.numeric(vapply(rows[c("var1:var4b", "var1:var5", "var2:var4b", "var2:var5")], `[`, character(1), 2))
  medians <- vapply(pars, function(p) stats::median(draws[[p]]), numeric(1))
  expect_equal(shown, unname(round(medians, 2)), tolerance = 1e-8)
})

test_that("tab_model() shows one column pair per response of a multivariate brms model (#677)", {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_installed("httr2")
  skip_if_not_installed("curl")
  skip_if_offline()
  m <- suppressWarnings(insight::download_model("brms_mv_2"))
  skip_if(is.null(m), "model not available")
  draws <- as.data.frame(brms::as_draws_df(m))
  tab <- tab_model(m)
  expect_match(tab$page.content, ">mpg<", fixed = TRUE)
  expect_match(tab$page.content, ">wt<", fixed = TRUE)
  rows <- tab_rows(tab)
  expect_named(rows, c("Intercept", "wt", "disp", "cyl", "hp"))
  expect_false(anyDuplicated(names(rows)) > 0)
  est <- vapply(
    c("b_mpg_Intercept", "b_mpg_wt", "b_wt_Intercept", "b_wt_disp"),
    function(p) stats::median(draws[[p]]), numeric(1)
  )
  expect_equal(as.numeric(rows[["Intercept"]][2]), unname(round(est[1], 2)), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["wt"]][2]), unname(round(est[2], 2)), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["Intercept"]][4]), unname(round(est[3], 2)), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["disp"]][4]), unname(round(est[4], 2)), tolerance = 1e-8)
})

test_that("tab_model() works for a multivariate cumulative brms model with resp_thres() (#677)", {
  skip_on_cran()
  # fits a Stan model (compilation and sampling take 100 s or more): opt in with SJPLOT_TEST_STAN=true
  skip_if_not(identical(Sys.getenv("SJPLOT_TEST_STAN"), "true"), "SJPLOT_TEST_STAN is not set to true")
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if_not_installed("cmdstanr")
  skip_if_not_installed("ordinal")
  skip_if(
    is.null(getExportedValue("cmdstanr", "cmdstan_version")(error_on_NA = FALSE)),
    "CmdStan is not installed"
  )
  # model of the issue: two responses with thresholds per group and discrimination
  d <- ordinal::wine
  d$Rating1 <- d$rating
  d$Rating2 <- d$rating
  # addition terms and mvbind() must be found without the namespace prefix
  bf <- brms::bf
  lf <- brms::lf
  mvbind <- brms::mvbind
  resp_thres <- brms::resp_thres
  m <- suppressWarnings(brms::brm(
    bf(mvbind(Rating1, Rating2) | resp_thres(4, gr = bottle) ~ temp * contact + (1 | o | judge)) +
      lf(disc ~ 0 + bottle, resp = "Rating1", cmc = FALSE) +
      lf(disc ~ 0 + bottle, resp = "Rating2", cmc = FALSE),
    data = d, family = brms::cumulative("probit"), init = 0, chains = 2, iter = 400,
    refresh = 0, seed = 1, backend = "cmdstanr", silent = 2
  ))
  tab <- withCallingHandlers(
    tab_model(
      m, transform = NULL, show.ci = 0.89, collapse.ci = TRUE, p.style = NULL,
      show.r2 = FALSE, show.re.var = FALSE, show.icc = FALSE
    ),
    warning = function(w) fail(paste("unexpected warning:", conditionMessage(w)))
  )
  rows <- tab_rows(tab)
  expect_false(anyDuplicated(names(rows)) > 0)
  draws <- as.data.frame(brms::as_draws_df(m))
  # two estimate columns, one per response; both contain the coefficients of temp and contact
  coef_rows <- rows[c("temp: warm", "contact: yes", "tempwarm:contactyes")]
  expect_true(all(vapply(coef_rows, function(r) all(nzchar(r[c(2, 3)])), logical(1))))
  # discrimination parameters appear only in the column of their response
  expect_true(all(nzchar(rows[["disc_Rating1_bottle2"]][2])))
  expect_false(nzchar(rows[["disc_Rating1_bottle2"]][3]))
  expect_false(nzchar(rows[["disc_Rating2_bottle2"]][2]))
  expect_true(nzchar(rows[["disc_Rating2_bottle2"]][3]))
  est <- as.numeric(sub("^(-?[0-9.]+).*", "\\1", rows[["tempwarm:contactyes"]][2:3]))
  medians <- vapply(
    c("b_Rating1_tempwarm:contactyes", "b_Rating2_tempwarm:contactyes"),
    function(p) stats::median(draws[[p]]), numeric(1)
  )
  expect_equal(est, unname(round(medians, 2)), tolerance = 1e-8)
})
