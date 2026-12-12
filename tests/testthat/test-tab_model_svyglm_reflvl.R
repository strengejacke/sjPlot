test_that("tab_model show.reflvl works for svyglm models with dashed labels", {
  skip_if_not_installed("survey")
  data("api", package = "survey")
  apistrat$ag <- cut(
    apistrat$meals,
    c(-1, 30, 60, 100),
    labels = c("0-30", "31-60", "61-100")
  )
  des <- survey::svydesign(
    id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc
  )
  m <- survey::svyglm(api00 ~ ag + enroll, design = des)

  cells <- function(x) {
    regmatches(x, gregexpr(">[^<>]+</td>", x))[[1]]
  }

  tab <- tab_model(m, show.reflvl = TRUE)
  rows <- cells(tab$page.content)
  expect_true(all(c(">0-30</td>", ">31-60</td>", ">61-100</td>") %in% rows))
  expect_true(grepl("<em>Reference</em>", tab$page.content, fixed = TRUE))
  expect_false(any(grepl("^>ag", rows)))
  expect_lt(match(">0-30</td>", rows), match(">31-60</td>", rows))
})
