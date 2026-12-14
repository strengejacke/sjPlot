test_that("css.centeralign right-aligns the data columns of tab_model()", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  default <- tab_model(m, use.viewer = FALSE)
  right <- tab_model(m, CSS = list(css.centeralign = "text-align:right;"), use.viewer = FALSE)

  expect_match(default$page.style, ".centeralign { text-align:center; }", fixed = TRUE)
  expect_match(right$page.style, ".centeralign { text-align:right; }", fixed = TRUE)
  expect_false(grepl(".centeralign { text-align:center; }", right$page.style, fixed = TRUE))

  # inline styles for knitr output
  td_pattern <- "<td style=\"[^\"]*text-align:(center|right);[^\"]*\">"
  cells <- function(x) regmatches(x$knitr, gregexpr(td_pattern, x$knitr))[[1]]
  expect_true(any(grepl("text-align:right;", cells(right), fixed = TRUE)))
  expect_false(any(grepl("text-align:center;  \">", cells(right), fixed = TRUE)))
})
