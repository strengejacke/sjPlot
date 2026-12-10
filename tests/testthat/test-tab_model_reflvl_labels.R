test_that("tab_model show.reflvl works with named pred.labels", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- stats::lm(mpg ~ cyl + wt, data = d)

  first_col <- function(...) {
    x <- tab_model(m, ...)$page.content
    rows <- regmatches(x, gregexpr("firsttablecol col1\">[^<]*</td>", x))[[1]]
    sub("</td>", "", sub(".*\">", "", rows))
  }

  labs <- c(cyl6 = "Six cyl", cyl8 = "Eight cyl", wt = "Weight")

  # reference row keeps its default label
  rows <- first_col(show.reflvl = TRUE, pred.labels = labs)
  expect_identical(rows[-1], c("(Intercept)", "cyl4", "Six cyl", "Eight cyl", "Weight"))
  x <- tab_model(m, show.reflvl = TRUE, pred.labels = labs)$page.content
  expect_match(x, "<em>Reference</em>", fixed = TRUE)

  # reference row is labelled when the name matches
  rows <- first_col(show.reflvl = TRUE, pred.labels = c(cyl4 = "Four cyl", labs))
  expect_identical(rows[-1], c("(Intercept)", "Four cyl", "Six cyl", "Eight cyl", "Weight"))

  # labels for terms that are not in the model add no rows
  rows <- first_col(show.reflvl = TRUE, pred.labels = c(labs, foo = "Unused"))
  expect_identical(rows[-1], c("(Intercept)", "cyl4", "Six cyl", "Eight cyl", "Weight"))

  # no reference rows without show.reflvl
  rows <- first_col(pred.labels = labs)
  expect_identical(rows[-1], c("(Intercept)", "Six cyl", "Eight cyl", "Weight"))
})

test_that("tab_model show.reflvl is ignored for unnamed pred.labels", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- stats::lm(mpg ~ cyl + wt, data = d)
  x <- tab_model(
    m,
    show.reflvl = TRUE,
    pred.labels = c("Int", "Six cyl", "Eight cyl", "Weight")
  )$page.content
  expect_match(x, ">Six cyl</td>", fixed = TRUE)
  expect_no_match(x, "Reference", fixed = TRUE)
})

test_that("tab_model show.reflvl respects terms and rm.terms", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$gear <- factor(d$gear)
  m <- stats::lm(mpg ~ cyl + gear + wt, data = d)

  first_col <- function(...) {
    x <- tab_model(m, ...)$page.content
    rows <- regmatches(x, gregexpr("firsttablecol col1\">[^<]*</td>", x))[[1]]
    sub("</td>", "", sub(".*\">", "", rows))
  }

  labs <- c(cyl6 = "Six", gear4 = "G4", wt = "Weight")

  # reference rows of factors that were not selected are not added
  rows <- first_col(show.reflvl = TRUE, pred.labels = labs, terms = c("cyl6", "cyl8"))
  expect_identical(rows[-1], c("cyl4", "Six", "cyl8"))

  # reference rows of selected factors are kept
  rows <- first_col(show.reflvl = TRUE, pred.labels = labs, terms = c("cyl6", "cyl8", "wt"))
  expect_identical(rows[-1], c("cyl4", "Six", "cyl8", "Weight"))

  # reference rows of removed factors are not added
  rows <- first_col(
    show.reflvl = TRUE,
    pred.labels = labs,
    rm.terms = c("gear4", "gear5")
  )
  expect_identical(rows[-1], c("(Intercept)", "cyl4", "Six", "cyl8", "Weight"))

  rows <- first_col(show.reflvl = TRUE, pred.labels = labs, rm.terms = c("cyl6", "cyl8"))
  expect_identical(rows[-1], c("(Intercept)", "gear3", "G4", "gear5", "Weight"))
})
