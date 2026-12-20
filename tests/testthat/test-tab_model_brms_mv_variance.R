get_model <- function(name) {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("brms")
  model <- try(insight::download_model(name), silent = TRUE)
  skip_if(inherits(model, "try-error") || is.null(model))
  model
}

table_text <- function(tab) paste(tab$page.content, collapse = " ")

test_that("tab_model shows no variance block for multivariate brms models", {
  model <- get_model("brms_mv_2")
  expect_message(tab_model(model, show.icc = TRUE, show.re.var = TRUE), "not shown")
  tab <- suppressMessages(tab_model(model, show.icc = TRUE, show.re.var = TRUE))
  expect_false(grepl("&sigma;|&tau;|ICC", table_text(tab)))
})

test_that("tab_model shows the variance ratio in its own row for brms models without get_variance()", {
  model <- get_model("brms_zi_2")
  expect_message(tab_model(model, show.icc = TRUE, show.re.var = TRUE), "not shown")
  tab <- suppressMessages(tab_model(model, show.icc = TRUE, show.re.var = TRUE))
  txt <- table_text(tab)
  # no sigma^2 and tau00 rows, which held posterior predictive variances
  expect_false(grepl("&sigma;|&tau;", txt))
  expect_true(grepl("ICC (variance decomposition)", txt, fixed = TRUE))
  # the adjusted ICC row is not used for this estimand
  expect_false(grepl(">ICC<", txt, fixed = TRUE))
})

test_that("tab_model does not show the message when variance rows are not requested", {
  model <- get_model("brms_zi_2")
  expect_no_message(tab_model(model, show.icc = FALSE, show.re.var = FALSE))
})

test_that("tab_model shows the get_variance() message of distributional brms models only with variance rows", {
  model <- get_model("brms_sigma_2")
  expect_message(tab_model(model, show.icc = TRUE, show.re.var = TRUE), "sigma")
  expect_no_message(tab_model(model, show.icc = FALSE, show.re.var = FALSE), message = "sigma")
})

test_that("tab_model keeps ICC and variance ratio in separate rows", {
  m1 <- get_model("brms_mixed_1")
  m2 <- get_model("brms_zi_2")
  tab <- suppressMessages(tab_model(m1, m2, show.icc = TRUE))
  txt <- table_text(tab)
  expect_true(grepl(">ICC<", txt, fixed = TRUE))
  expect_true(grepl("ICC (variance decomposition)", txt, fixed = TRUE))
})
