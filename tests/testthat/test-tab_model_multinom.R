test_that("tab_model matches response levels of several multinomial models", {
  skip_if_not_installed("nnet")
  set.seed(1)
  d <- data.frame(
    prog = factor(sample(c("a", "b", "c"), 200, TRUE)),
    ses = factor(sample(c("l", "m", "h"), 200, TRUE)),
    write = rnorm(200, 50, 10)
  )
  m1 <- nnet::multinom(prog ~ ses + write, data = d, trace = FALSE)
  m2 <- nnet::multinom(prog ~ ses, data = d, trace = FALSE)

  count_term <- function(tab, term) {
    lengths(regmatches(tab$page.content, gregexpr(sprintf(">%s</td>", term), tab$page.content, fixed = TRUE)))
  }
  tab1 <- tab_model(m1)
  tab2 <- tab_model(m1, m2)
  expect_identical(count_term(tab2, "ses [l]"), count_term(tab1, "ses [l]"))
  expect_identical(count_term(tab2, "(Intercept)"), count_term(tab1, "(Intercept)"))
})
