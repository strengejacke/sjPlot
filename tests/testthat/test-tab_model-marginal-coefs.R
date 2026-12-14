test_that("tab_model shows marginal coefficients of GLMMadaptive models", {
  skip_on_cran()
  skip_if_not_installed("GLMMadaptive")

  set.seed(1234)
  n <- 80
  k <- 5
  d <- data.frame(
    id = rep(seq_len(n), each = k),
    time = rep(seq_len(k), n),
    sex = rep(gl(2, n / 2, labels = c("male", "female")), each = k)
  )
  eta <- c(model.matrix(~ sex * time, d) %*% c(-2, -0.25, 0.25, -0.05)) +
    rep(rnorm(n, sd = 0.7), each = k)
  d$y <- rbinom(n * k, 1, plogis(eta))
  m <- GLMMadaptive::mixed_model(y ~ sex * time, random = ~ 1 | id, data = d, family = binomial())

  mc_args <- list(M = 300, K = 3, cores = 1)
  ref <- GLMMadaptive::marginal_coefs(
    m, std_errors = TRUE, M = 300, K = 3, cores = 1, seed = 1234
  )$coef_table

  cells <- function(x, label) {
    rows <- strsplit(x$page.content, "<tr", fixed = TRUE)[[1]]
    row_html <- grep(paste0(">", label, "<"), rows, fixed = TRUE, value = TRUE)[1]
    gsub("<[^>]+>", "", regmatches(row_html, gregexpr("<td[^>]*>.*?</td>", row_html, perl = TRUE))[[1]])
  }
  fmt <- function(x) gsub("-", "&#45;", sprintf("%.2f", x), fixed = TRUE)

  # default: conditional coefficients
  default <- tab_model(m, transform = NULL, show.ci = FALSE, show.se = TRUE, use.viewer = FALSE)
  expect_identical(cells(default, "time")[2], fmt(unname(GLMMadaptive::fixef(m)["time"])))

  marg <- tab_model(
    m, transform = NULL, show.ci = FALSE, show.se = TRUE, marginal.coefs = mc_args, use.viewer = FALSE
  )
  expect_identical(cells(marg, "time")[2], fmt(ref["time", "Estimate"]))
  expect_identical(cells(marg, "time")[3], fmt(ref["time", "Std.Err"]))
  expect_identical(cells(marg, "(Intercept)")[2], fmt(ref["(Intercept)", "Estimate"]))
  expect_false(identical(cells(marg, "time")[2], cells(default, "time")[2]))
})

test_that("marginal.coefs has no effect on other models", {
  m <- lm(mpg ~ wt, data = mtcars)
  a <- tab_model(m, use.viewer = FALSE)
  expect_warning(
    tab_model(m, marginal.coefs = TRUE, use.viewer = FALSE),
    "only available for models fitted with"
  )
  b <- suppressWarnings(tab_model(m, marginal.coefs = TRUE, use.viewer = FALSE))
  expect_identical(a$page.content, b$page.content)
})

test_that("marginal.coefs keeps zero-inflation rows and warns about ignored options", {
  skip_on_cran()
  skip_if_not_installed("GLMMadaptive")

  set.seed(1)
  n <- 60
  k <- 4
  d <- data.frame(id = rep(seq_len(n), each = k), x = rnorm(n * k))
  b <- rep(rnorm(n, sd = 0.5), each = k)
  zi <- rbinom(n * k, 1, plogis(-0.5 + 0.6 * d$x))
  d$y <- ifelse(zi == 1, 0, rpois(n * k, exp(0.8 + 0.3 * d$x + b)))
  m <- GLMMadaptive::mixed_model(
    y ~ x, random = ~ 1 | id, data = d,
    family = GLMMadaptive::zi.poisson(), zi_fixed = ~ x
  )
  mc_args <- list(M = 200, K = 3, cores = 1)
  ref <- GLMMadaptive::marginal_coefs(m, std_errors = TRUE, M = 200, K = 3, cores = 1, seed = 1234)$coef_table
  cond <- GLMMadaptive::fixef(m)
  zi_coef <- GLMMadaptive::fixef(m, "zero_part")

  dat <- tidy_model(
    m, ci.lvl = 0.95, tf = NULL, type = "est", robust = list(vcov.fun = NULL, vcov.args = NULL),
    facets = FALSE, show.zeroinf = TRUE
  )
  expect_message(tidy_marginal_coefs(dat, m, 0.95, mc_args, NULL), "zero-inflated")
  out <- suppressMessages(tidy_marginal_coefs(dat, m, 0.95, mc_args, NULL))
  count <- out$wrap.facet == "conditional"
  expect_equal(out$estimate[count], unname(ref[, "Estimate"]), tolerance = 1e-8)
  expect_equal(out$estimate[!count], unname(zi_coef), tolerance = 1e-8)
  expect_equal(out$p.value[!count], dat$p.value[!count], tolerance = 1e-8)
  expect_false(isTRUE(all.equal(out$estimate[count], unname(cond))))
  expect_false(anyNA(out$estimate))

  # printed zero-inflation section has no missing values
  html <- suppressMessages(tab_model(m, marginal.coefs = mc_args, transform = NULL, use.viewer = FALSE))
  expect_false(grepl(">NA<", html$page.content, fixed = TRUE))

  # ignored options
  expect_warning(
    suppressMessages(tab_model(m, marginal.coefs = mc_args, p.adjust = "bonferroni", use.viewer = FALSE)),
    "ignores `p.adjust`"
  )
  expect_warning(
    check_marginal_coefs_args(list(m), NULL, "vcovCL", TRUE, "kr", "std"),
    "ignores `vcov.fun`, `bootstrap`, `p.val`, `show.std`"
  )
})

test_that("marginal.coefs warns for mixed models that are not GLMMadaptive models", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  expect_warning(
    tab_model(m, marginal.coefs = TRUE, use.viewer = FALSE),
    "`lmerMod`"
  )
})
