# returns the cells of the table row that contains `label`
row_cells <- function(x, label) {
  rows <- strsplit(x$page.content, "<tr", fixed = TRUE)[[1]]
  row_html <- grep(paste0(">", label, "<"), rows, fixed = TRUE, value = TRUE)[1]
  cells <- regmatches(row_html, gregexpr("<td[^>]*>.*?</td>", row_html, perl = TRUE))[[1]]
  gsub("<[^>]+>", "", cells)
}

fmt <- function(p) sprintf("%.4f", p)

m1 <- lm(mpg ~ wt + hp, data = mtcars)
m2 <- lm(mpg ~ wt + qsec, data = mtcars)
p1 <- summary(m1)$coefficients[, 4]
p2 <- summary(m2)$coefficients[, 4]
tab <- function(...) {
  tab_model(m1, m2, show.ci = FALSE, show.se = FALSE, digits.p = 4, use.viewer = FALSE, ...)
}

test_that("p.adjust adjusts each model separately by default", {
  out <- tab(p.adjust = "bonferroni")
  expect_identical(row_cells(out, "hp")[3], fmt(min(1, p1[["hp"]] * 3)))
  expect_identical(row_cells(out, "qsec")[5], fmt(min(1, p2[["qsec"]] * 3)))
})

test_that("p.adjust.across adjusts all models together", {
  out <- tab(p.adjust = "bonferroni", p.adjust.across = TRUE)
  expect_identical(row_cells(out, "hp")[3], fmt(p1[["hp"]] * 6))
  expect_identical(row_cells(out, "qsec")[5], fmt(p2[["qsec"]] * 6))

  # reference: stats::p.adjust on the pooled p-values
  adj <- stats::p.adjust(c(p1, p2), "holm")
  out <- tab(p.adjust = "holm", p.adjust.across = TRUE)
  expect_identical(row_cells(out, "hp")[3], fmt(adj[["hp"]]))
  expect_identical(row_cells(out, "qsec")[5], fmt(adj[["qsec"]]))
})

test_that("p.adjust.n sets the number of comparisons", {
  out <- tab(p.adjust = "bonferroni", p.adjust.n = 10)
  expect_identical(row_cells(out, "hp")[3], fmt(p1[["hp"]] * 10))
  expect_identical(row_cells(out, "qsec")[5], fmt(p2[["qsec"]] * 10))

  out <- tab(p.adjust = "bonferroni", p.adjust.across = TRUE, p.adjust.n = 20)
  expect_identical(row_cells(out, "hp")[3], fmt(p1[["hp"]] * 20))
})

test_that("p.adjust.across and p.adjust.n need a base R method", {
  expect_error(tab(p.adjust.across = TRUE), "p.adjust")
  expect_error(tab(p.adjust = "tukey", p.adjust.across = TRUE), "p.adjust.methods")
})

test_that("standardized p-values are adjusted from their own p-values", {
  m <- lm(mpg ~ wt * hp, data = mtcars)
  p_raw <- summary(m)$coefficients[, 4]
  p_std <- parameters::p_value(datawizard::standardize(m))$p
  terms <- c("(Intercept)", "wt", "hp", "wt \u00d7 hp")
  p_cols <- function(out) {
    cells <- lapply(terms, function(x) row_cells(out, x))
    # columns: term, estimate, std. beta, p, std. p
    list(
      p = vapply(cells, function(x) x[4], character(1)),
      std = vapply(cells, function(x) x[5], character(1))
    )
  }
  tab_std <- function(...) {
    tab_model(
      m, show.ci = FALSE, show.se = FALSE, show.std = TRUE, digits.p = 4,
      use.viewer = FALSE, ...
    )
  }
  check <- function(out, method, n = length(p_raw)) {
    cols <- p_cols(out)
    fmt4 <- function(p) sub("^0.0000$", "&lt;0.0001", fmt(p))
    expect_identical(cols$p, fmt4(stats::p.adjust(p_raw, method, n)))
    expect_identical(cols$std, fmt4(stats::p.adjust(p_std, method, n)))
  }

  check(tab_std(p.adjust = "bonferroni", p.adjust.n = 4), "bonferroni")
  check(tab_std(p.adjust = "holm", p.adjust.across = TRUE), "holm")
  check(tab_std(p.adjust = "BH", p.adjust.across = TRUE), "BH")
  # same result as without the new arguments
  check(tab_std(p.adjust = "bonferroni"), "bonferroni")
  # larger family
  check(tab_std(p.adjust = "bonferroni", p.adjust.n = 8), "bonferroni", n = 8)
})

test_that("p.adjust.n must not be smaller than the number of p-values", {
  expect_error(tab(p.adjust = "holm", p.adjust.n = 2), "p.adjust.n")
})
