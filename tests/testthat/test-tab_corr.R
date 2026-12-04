test_that("tab_corr can omit the method footer without hiding the title", {
  data <- mtcars[c("mpg", "disp", "wt")]
  title <- "Correlations"
  footer <- "Computed correlation used pearson-method with listwise-deletion."
  shown <- tab_corr(data, title = title, use.viewer = FALSE)
  hidden <- tab_corr(data, title = title, use.viewer = FALSE, show.method = FALSE)

  for (output in c("page.content", "page.complete", "knitr")) {
    expect_match(shown[[output]], footer, fixed = TRUE)
    expect_false(grepl(footer, hidden[[output]], fixed = TRUE))
    expect_match(hidden[[output]], title, fixed = TRUE)
  }
})
