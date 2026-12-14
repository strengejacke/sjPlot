skip_on_cran()
skip_if_not_installed("sandwich")

d <- iris
d$cl <- factor(rep(LETTERS[1:8], length.out = nrow(d)))
d1 <- d[d$Petal.Width >= 1, ]
d2 <- d[d$Petal.Width < 1, ]
f <- Petal.Length ~ Sepal.Length + Sepal.Width
m <- list(lm(f, d), lm(f, d1), lm(f, d2))
cl <- list(d$cl, d1$cl, d2$cl)

se_cells <- function(x) {
  txt <- gsub("<[^>]+>", " ", x$knitr)
  txt <- gsub("[[:space:]]+", " ", txt)
  regmatches(txt, gregexpr("[0-9]+[.][0-9]{2}", txt))[[1]]
}

test_that("tab_model() accepts one vcov.args list per model", {
  out <- tab_model(
    m[[1]], m[[2]], m[[3]],
    vcov.fun = "CL",
    vcov.args = lapply(cl, function(x) list(cluster = x, type = "HC1")),
    show.se = TRUE, show.ci = FALSE, show.p = FALSE
  )
  ref <- unlist(lapply(seq_along(m), function(i) {
    sqrt(diag(sandwich::vcovCL(m[[i]], cluster = cl[[i]], type = "HC1")))
  }))
  cells <- se_cells(out)
  expect_true(all(sprintf("%.2f", ref) %in% cells))
})

test_that("tab_model() accepts one vcov.fun per model", {
  out <- tab_model(
    m[[1]], m[[2]],
    vcov.fun = c("HC0", "HC3"),
    show.se = TRUE, show.ci = FALSE, show.p = FALSE
  )
  ref <- c(
    sqrt(diag(sandwich::vcovHC(m[[1]], type = "HC0"))),
    sqrt(diag(sandwich::vcovHC(m[[2]], type = "HC3")))
  )
  expect_true(all(sprintf("%.2f", ref) %in% se_cells(out)))
})

test_that("tab_model() recycles a single vcov.args list", {
  out1 <- tab_model(m[[1]], m[[1]], vcov.fun = "HC1", show.se = TRUE)
  out2 <- tab_model(m[[1]], m[[1]], vcov.fun = list("HC1", "HC1"), show.se = TRUE)
  expect_identical(out1$knitr, out2$knitr)
})

test_that("tab_model() errors for a vcov.args list of the wrong length", {
  expect_error(
    tab_model(m[[1]], m[[2]], vcov.fun = "CL", vcov.args = list(list(cluster = cl[[1]]))),
    "one element per model"
  )
})
