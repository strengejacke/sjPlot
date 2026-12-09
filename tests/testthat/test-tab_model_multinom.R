count_term <- function(tab, term) {
  lengths(regmatches(tab$page.content, gregexpr(sprintf(">%s</td>", term), tab$page.content, fixed = TRUE)))
}

multinom_data <- function() {
  set.seed(1)
  data.frame(
    prog = factor(sample(c("a", "b", "c"), 200, TRUE)),
    ses = factor(sample(c("l", "m", "h"), 200, TRUE)),
    write = rnorm(200, 50, 10)
  )
}

test_that("tab_model matches response levels of several multinomial models", {
  skip_if_not_installed("nnet")
  d <- multinom_data()
  m1 <- nnet::multinom(prog ~ ses + write, data = d, trace = FALSE)
  m2 <- nnet::multinom(prog ~ ses, data = d, trace = FALSE)

  tab1 <- tab_model(m1)
  tab2 <- tab_model(m1, m2)
  expect_identical(count_term(tab2, "ses [l]"), count_term(tab1, "ses [l]"))
  expect_identical(count_term(tab2, "(Intercept)"), count_term(tab1, "(Intercept)"))
})

test_that("tab_model shows response levels of one categorical model side by side", {
  skip_if_not_installed("mclogit")
  m <- mclogit::mblogit(prog ~ ses + write, data = multinom_data(), trace = FALSE)

  tab <- tab_model(m)
  expect_match(tab$page.content, ">prog: b</th>", fixed = TRUE)
  expect_match(tab$page.content, ">prog: c</th>", fixed = TRUE)
  expect_identical(count_term(tab, "(Intercept)"), 1L)
})
