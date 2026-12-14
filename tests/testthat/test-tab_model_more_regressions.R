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
})

test_that("tab_model() for coxph matches summary(): estimates, CI and p (#850, #861)", {
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$w <- ifelse(lung$ph.ecog %in% 0:1, 1, 2)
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
      # p < 0.05 if and only if the hazard ratio CI excludes 1
      ci_num <- s$conf.int[term, c("lower .95", "upper .95")]
      expect_identical(p < 0.05, ci_num[1] > 1 || ci_num[2] < 1, info = info)
    }
  }
})

test_that("tab_model() shows AIC and AICc of forecast::Arima (#889)", {
  skip_if_not_installed("forecast")
  fit <- forecast::Arima(datasets::lh, order = c(1, 0, 0))
  tab <- suppressWarnings(tab_model(fit, show.aic = TRUE, show.aicc = TRUE))
  expect_equal(as.numeric(summary_cell(tab, "AIC")), round(stats::AIC(fit), 3), tolerance = 1e-8)
  expect_equal(as.numeric(summary_cell(tab, "AICc")), round(fit$aicc, 3), tolerance = 1e-8)
})

test_that("tab_model() shows random effects for spaMM models (#969)", {
  skip_on_cran()
  skip_if_not_installed("spaMM")
  skip_if_not_installed("lme4")
  skip_if(
    utils::packageVersion("insight") < "1.7.0.29",
    "insight with get_variance() for spaMM models (easystats/insight#1384) is required"
  )
  m <- spaMM::fitme(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  tab <- suppressMessages(suppressWarnings(tab_model(m)))
  expect_match(tab$page.content, "Random Effects", fixed = TRUE)
  expect_match(tab$page.content, "ICC", fixed = TRUE)
  expect_match(tab$page.content, "&tau;<sub>00</sub>", fixed = TRUE)
})

# brms models with small simulated data, fitted with cmdstanr (skipped when cmdstan is not installed)
skip_if_no_cmdstan <- function() {
  skip_on_cran()
  skip_if_not_installed("brms")
  skip_if_not_installed("cmdstanr")
  cmdstan_version <- getNamespace("cmdstanr")$cmdstan_version
  skip_if(is.null(tryCatch(cmdstan_version(error_on_NA = FALSE), error = function(e) NULL)), "no CmdStan")
}

fit_brms <- function(...) {
  suppressMessages(suppressWarnings(brms::brm(
    ...,
    backend = "cmdstanr", chains = 2, iter = 600, refresh = 0, silent = 2, seed = 1
  )))
}

brms_data <- function() {
  set.seed(1)
  n <- 150
  d <- data.frame(
    a = rnorm(n), b = rnorm(n),
    c = factor(sample(c("u", "v"), n, TRUE)),
    m = ordered(sample.int(4, n, TRUE))
  )
  d$y <- 1 + 0.5 * d$a + 0.3 * as.integer(d$m) + 0.4 * d$a * d$b + rnorm(n)
  d
}

post_median <- function(m, pars) {
  draws <- as.data.frame(brms::as_draws_df(m))
  vapply(pars, function(p) stats::median(draws[[p]]), numeric(1))
}

test_that("tab_model() lists main effects and interactions of brms models with mo() (#646)", {
  skip_if_no_cmdstan()
  m <- fit_brms(y ~ (a + mo(m) + c) * b, data = brms_data())
  rows <- tab_rows(tab_model(m))
  expect_true(all(c("Intercept", "a", "b", "a:b", "m", "m:b") %in% names(rows)))
  expect_true(any(grepl("^c.*:b$", names(rows))))
  est <- post_median(m, c("b_Intercept", "b_a", "b_b", "b_a:b", "bsp_mom", "bsp_mom:b"))
  shown <- as.numeric(vapply(rows[c("Intercept", "a", "b", "a:b", "m", "m:b")], `[`, character(1), 2))
  expect_equal(shown, unname(round(est, 2)), tolerance = 1e-8)
})

test_that("tab_model() estimates of a skew_normal brms model equal the posterior medians (#748)", {
  skip_if_no_cmdstan()
  d <- brms_data()
  d$ys <- d$y + rexp(nrow(d))
  m <- fit_brms(ys ~ a, data = d, family = brms::skew_normal())
  rows <- tab_rows(tab_model(m))
  est <- post_median(m, c("b_Intercept", "b_a"))
  expect_equal(as.numeric(rows[["Intercept"]][2]), unname(round(est[1], 2)), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["a"]][2]), unname(round(est[2], 2)), tolerance = 1e-8)
})

test_that("tab_model() works for a multivariate cumulative brms model (#677)", {
  skip_if_no_cmdstan()
  d <- brms_data()
  d$r1 <- ordered(cut(d$y, c(-Inf, -1, 0.5, 2, Inf), labels = 1:4))
  d$r2 <- ordered(cut(d$b + rnorm(nrow(d)), c(-Inf, -0.5, 0.5, Inf), labels = 1:3))
  m <- fit_brms(brms::bf(r1 ~ a) + brms::bf(r2 ~ a), data = d, family = brms::cumulative())
  tab <- tab_model(m)
  expect_match(tab$page.content, ">r1<", fixed = TRUE)
  expect_match(tab$page.content, ">r2<", fixed = TRUE)
  rows <- tab_rows(tab)
  est <- exp(post_median(m, c("b_r1_a", "b_r2_a")))
  expect_equal(as.numeric(rows[["a"]][2]), unname(round(est[1], 2)), tolerance = 1e-8)
  expect_equal(as.numeric(rows[["a"]][4]), unname(round(est[2], 2)), tolerance = 1e-8)
  expect_length(grep("^Intercept", names(rows)), 3)
})
