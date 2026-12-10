test_that("tab_model labels the response columns of a multivariate model", {
  skip_on_cran()
  skip_if_not_installed("brms")
  # responses cyl, gear and carb; the table shows them in the columns carb, cyl, gear
  model <- try(insight::download_model("brms_mv_1"), silent = TRUE)
  skip_if(inherits(model, "try-error") || is.null(model))
  headers <- function(tab) {
    x <- regmatches(tab$page.content, gregexpr("firsttablerow\">[^<]*", tab$page.content))[[1]]
    sub("firsttablerow\">", "", x, fixed = TRUE)
  }
  expect_identical(headers(tab_model(model)), c("carb", "cyl", "gear"))
  expect_identical(
    headers(tab_model(model, dv.labels = c("Carburetors", "Cylinders", "Gears"))),
    c("Carburetors", "Cylinders", "Gears")
  )
})
