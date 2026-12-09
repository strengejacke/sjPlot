test_that("tab_model counts groups of nested random effects", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(
    A = factor(rep(1:5, each = 20)),
    B = factor(rep(rep(1:2, each = 10), 5)),
    x = rnorm(100)
  )
  d$y <- rnorm(100) + as.numeric(d$A)
  m <- suppressMessages(suppressWarnings(lme4::lmer(y ~ x + (1 | A / B), data = d)))
  expect_identical(unname(lme4::ngrps(m)), c(10L, 5L))

  tab <- tab_model(m)
  expect_match(tab$page.content, ">10</td>", fixed = TRUE)
  expect_match(tab$page.content, ">5</td>", fixed = TRUE)
  expect_no_match(tab$page.content, ">2</td>", fixed = TRUE)
})
