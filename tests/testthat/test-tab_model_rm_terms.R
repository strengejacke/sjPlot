test_that("tab_model rm.terms removes factor levels when show.reflvl = TRUE", {
  d <- mtcars
  d$g <- factor(rep(letters[1:4], 8))
  m <- stats::glm(mpg ~ g + wt, data = d)

  cells <- function(x) {
    regmatches(x, gregexpr(">[a-z()A-Z]+</td>", x))[[1]]
  }

  tab <- tab_model(m, rm.terms = "g [b,c]", show.reflvl = TRUE)
  rows <- cells(tab$page.content)
  expect_true(all(c(">a</td>", ">d</td>") %in% rows))
  expect_false(any(c(">b</td>", ">c</td>") %in% rows))
})
