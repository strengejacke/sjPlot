test_that("tab_model accepts one transformation per model", {
  m1 <- glm(am ~ wt, data = mtcars, family = binomial)
  m2 <- glm(vs ~ wt, data = mtcars, family = binomial)
  html <- function(...) {
    out <- suppressWarnings(
      tab_model(..., show.se = TRUE, file = tempfile(fileext = ".html"))
    )
    gsub("&#45;", "-", out$knitr, fixed = TRUE)
  }
  # estimate and SE of the coefficient rows: one column pair per model
  coefs <- function(h, n.models) {
    rows <- strsplit(h, "</tr>", fixed = TRUE)[[1]]
    rows <- lapply(rows, function(r) {
      as.numeric(regmatches(r, gregexpr("(?<=>)-?[0-9]+[.][0-9]{2}(?=</td>)", r, perl = TRUE))[[1]])
    })
    do.call(rbind, rows[lengths(rows) == 2L * n.models])
  }
  headings <- function(h) regmatches(h, gregexpr("Odds Ratios|Log-Odds", h))[[1]]

  for (tf in list(list("exp", NULL), c("exp", "identity"), list("exp", "identity"))) {
    h <- html(m1, m2, transform = tf)
    both <- coefs(h, 2L)
    expect_identical(both[, 1:2], coefs(html(m1, transform = "exp"), 1L), info = deparse(tf))
    expect_identical(both[, 3:4], coefs(html(m2, transform = NULL), 1L), info = deparse(tf))
    expect_identical(headings(h), c("Odds Ratios", "Log-Odds"))
  }

  h <- html(m1, m2, transform = list(NULL, "exp"))
  both <- coefs(h, 2L)
  expect_identical(both[, 1:2], coefs(html(m1, transform = NULL), 1L))
  expect_identical(both[, 3:4], coefs(html(m2, transform = "exp"), 1L))
  expect_identical(headings(h), c("Log-Odds", "Odds Ratios"))

  expect_error(
    tab_model(m1, m2, transform = list("exp", NULL, "exp"), file = tempfile(fileext = ".html")),
    "one element per model"
  )
})
