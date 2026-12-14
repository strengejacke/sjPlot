# Creates brms_mv_mo.rds, a small multivariate brms model with a monotonic
# effect, used in test-plot_model_simplex.R. Requires brms and cmdstanr.
# Run from the package root: Rscript tests/testthat/fixtures/make-brms_mv_mo.R
library(brms)
set.seed(746)
d <- data.frame(
  x = rnorm(120),
  m = ordered(sample.int(4, 120, replace = TRUE))
)
d$y1 <- 0.5 * d$x + 0.3 * as.numeric(d$m) + rnorm(120)
d$y2 <- 0.2 * as.numeric(d$m) + rnorm(120)
fit <- brm(
  bf(y1 ~ x + mo(m)) + bf(y2 ~ x + mo(m)) + set_rescor(TRUE),
  data = d, chains = 2, iter = 600, seed = 746, refresh = 0,
  backend = "cmdstanr"
)
saveRDS(fit, "tests/testthat/fixtures/brms_mv_mo.rds", compress = "xz")
