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
