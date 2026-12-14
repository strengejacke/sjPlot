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
  b <- tab_model(m, marginal.coefs = TRUE, use.viewer = FALSE)
  expect_identical(a$page.content, b$page.content)
})
