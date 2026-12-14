test_that("options(sjPlot.tab_model.strings) sets default headings", {
  m <- lm(mpg ~ wt, data = mtcars)
  html <- function(...) {
    suppressWarnings(tab_model(m, file = tempfile(fileext = ".html"), ...))$knitr
  }
  expect_false(grepl("Konf", html(), fixed = TRUE))

  old <- options(sjPlot.tab_model.strings = c(ci = "Konf.int.", p = "p-Wert", est = "Schaetzer"))
  on.exit(options(old))
  out <- html()
  expect_true(all(vapply(c("Konf.int.", "p-Wert", "Schaetzer"), grepl, logical(1), x = out, fixed = TRUE)))
  expect_false(grepl(">Estimates<", out, fixed = TRUE))

  # explicit arguments take precedence over the option
  out <- html(string.ci = "KI")
  expect_true(grepl(">KI<", out, fixed = TRUE))
  expect_false(grepl("Konf.int.", out, fixed = TRUE))
  expect_true(grepl("p-Wert", out, fixed = TRUE))
  out <- html(strings = c(p = "pp"))
  expect_true(grepl(">pp<", out, fixed = TRUE))
  expect_false(grepl("p-Wert", out, fixed = TRUE))

  # est replaces only the generic heading, not scale-specific headings
  mg <- glm(am ~ wt, data = mtcars, family = binomial())
  out <- suppressWarnings(tab_model(mg, file = tempfile(fileext = ".html")))$knitr
  expect_true(grepl("Odds Ratios", out, fixed = TRUE))
  expect_false(grepl("Schaetzer", out, fixed = TRUE))
  expect_true(grepl("Konf.int.", out, fixed = TRUE))

  # an explicit string.est still replaces every estimate heading
  out <- suppressWarnings(tab_model(mg, string.est = "Est", file = tempfile(fileext = ".html")))$knitr
  expect_true(grepl(">Est<", out, fixed = TRUE))
})
