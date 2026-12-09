test_that("tab_model closes every table row in random-effects sections", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  html <- suppressMessages(tab_model(model))$knitr
  expect_identical(
    lengths(regmatches(html, gregexpr("<tr>", html, fixed = TRUE))),
    lengths(regmatches(html, gregexpr("</tr>", html, fixed = TRUE)))
  )
})
