d <- data.frame(
  sex = rep(c("f", "m"), c(60, 100)),
  age = c(rep(c("old", "young"), c(15, 45)), rep(c("old", "young"), c(25, 75)))
)

cells <- function(html) {
  rows <- strsplit(html, "<tr>", fixed = TRUE)[[1]]
  lapply(rows, function(r) {
    m <- regmatches(r, gregexpr("<(td|th)[^>]*>(.*?)</(td|th)>", r))[[1]]
    gsub("<[^>]+>", "", m)
  })
}

test_that("tab_xtab keeps one cell per category by default", {
  out <- tab_xtab(d$sex, d$age, show.row.prc = TRUE, show.summary = FALSE, use.viewer = FALSE)
  expect_match(out$page.content, "<br>", fixed = TRUE)
})

test_that("tab_xtab(separate.cols = TRUE) puts N and row percentage in separate columns", {
  out <- tab_xtab(d$sex, d$age, show.row.prc = TRUE, separate.cols = TRUE, show.summary = FALSE, prc.sign = "%", use.viewer = FALSE)
  expect_no_match(out$page.content, "<br>", fixed = TRUE)
  rows <- cells(out$page.content)
  rows <- rows[lengths(rows) > 0]
  # header rows: variable names, categories, sub-headings
  expect_equal(rows[[3]], rep(c("N", "Row %"), 3))
  # row f: old 15 (25.0%), young 45 (75.0%), total 60 (100%)
  tab <- table(d$sex, d$age)
  pct <- round(100 * prop.table(tab, 1), 1)
  f <- trimws(rows[[4]])
  expect_equal(f[2], as.character(tab["f", "old"]))
  expect_equal(as.numeric(sub("%", "", f[3], fixed = TRUE)), as.numeric(pct["f", "old"]))
  expect_equal(f[4], as.character(tab["f", "young"]))
  expect_equal(f[6], "60")
  expect_equal(f[7], "100%")
  # every data row has one label cell and 2 cells for each of 3 columns
  expect_true(all(lengths(rows[4:6]) == 7))
  expect_match(out$page.content, "colspan=\"2\"", fixed = TRUE)
  expect_match(out$knitr, "<td", fixed = TRUE)
})

test_that("tab_xtab(separate.cols = TRUE) labels row and column percentages", {
  out <- tab_xtab(
    d$sex, d$age,
    show.row.prc = TRUE, show.col.prc = TRUE, show.exp = TRUE,
    separate.cols = TRUE, show.summary = TRUE,
    string.stats = c(row = "Zeile %"), use.viewer = FALSE
  )
  rows <- cells(out$page.content)
  rows <- rows[lengths(rows) > 0]
  expect_equal(rows[[3]], rep(c("N", "Expected", "Zeile %", "Col %"), 3))
  # summary cell spans the label column and all sub-columns
  expect_match(out$page.content, "class=\"summary tdata\" colspan=\"13\"", fixed = TRUE)
})
