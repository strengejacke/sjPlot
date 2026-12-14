skip_on_cran()
skip_if_not_installed("pscl")

# terms and rm.terms accept unprefixed names for zeroinfl models (#864)
set.seed(1)
d <- data.frame(x1 = rnorm(300), x2 = rnorm(300), x3 = rnorm(300))
d$y <- rpois(300, exp(0.3 + 0.3 * d$x1 + 0.2 * d$x2)) * rbinom(300, 1, 0.7)
m <- pscl::zeroinfl(y ~ x1 * x2 + x3 | x1 + x3, data = d)

test_that("plot_model() selects zeroinfl terms by unprefixed name", {
  out <- plot_model(m, terms = "x1:x2")$data
  expect_identical(as.character(out$term), "count_x1:x2")
  out <- plot_model(m, rm.terms = c("x1", "x2", "x1:x2"))$data
  expect_setequal(as.character(out$term), c("count_x3", "zero_x3"))
})

test_that("plot_models() removes zeroinfl terms by unprefixed name", {
  out <- plot_models(m, rm.terms = "x3")$data
  expect_false(any(grepl("x3", out$term)))
})
