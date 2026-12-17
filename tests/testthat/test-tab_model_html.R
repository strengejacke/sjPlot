test_that("tab_model closes every table row in random-effects sections", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  html <- suppressMessages(tab_model(model))$knitr
  expect_identical(
    lengths(regmatches(html, gregexpr("<tr>", html, fixed = TRUE))),
    lengths(regmatches(html, gregexpr("</tr>", html, fixed = TRUE)))
  )
})

test_that("tab_model keeps the single significance star in knitted output", {
  skip_if_not_installed("rmarkdown")
  skip_if_not(rmarkdown::pandoc_available())

  model <- lm(mpg ~ wt + hp, data = mtcars)
  input <- tempfile(fileext = ".md")
  output <- tempfile(fileext = ".html")
  on.exit(unlink(c(input, output)), add = TRUE)

  writeLines(tab_model(model, p.style = "stars")$knitr, input)
  rmarkdown::pandoc_convert(input, from = "markdown", to = "html", output = output)

  html <- paste(readLines(output, warn = FALSE), collapse = "\n")
  expect_match(html, "* p&lt;0.05", fixed = TRUE)
  expect_false(grepl("<li>p&lt;0.05", html, fixed = TRUE))
})
