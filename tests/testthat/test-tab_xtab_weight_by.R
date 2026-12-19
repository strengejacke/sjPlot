test_that("tab_xtab() gives a clear error when a third variable is passed as weights", {
  data(efc, package = "sjPlot")
  expect_error(
    tab_xtab(efc$e42dep, efc$c172code, efc$c161sex),
    regexp = "weight.by",
    fixed = TRUE
  )
})

test_that("tab_xtab() checks the length of weight.by", {
  x <- c(1, 1, 2, 2)
  y <- c(1, 2, 1, 2)
  expect_error(tab_xtab(x, y, weight.by = c(1, 2)), regexp = "length", fixed = TRUE)
})

test_that("tab_xtab() accepts complete numeric weights", {
  x <- c(1, 1, 2, 2)
  y <- c(1, 2, 1, 2)
  expect_s3_class(tab_xtab(x, y, weight.by = c(1, 1, 2, 2)), "sjTable")
})

test_that("the error for a third variable points to grouped sjtab()", {
  data(efc, package = "sjPlot")
  expect_error(tab_xtab(efc$e42dep, efc$c172code, efc$c161sex), regexp = "group_by", fixed = TRUE)
})

test_that("sjtab() on grouped data gives one table per level of a third variable (#97)", {
  skip_if_not_installed("dplyr")
  data(efc, package = "sjPlot")
  out <- efc |>
    dplyr::group_by(c161sex) |>
    sjtab(e42dep, c172code, fun = "xtab", show.row.prc = TRUE, use.viewer = FALSE)
  html <- out$page.content
  expect_equal(lengths(regmatches(html, gregexpr("<table", html))), 2)
  # one caption per level of the third variable
  expect_match(html, "Male", fixed = TRUE)
  expect_match(html, "Female", fixed = TRUE)
  # in each table, the counts equal those of a two-way table of the subgroup
  counts <- function(x) {
    as.integer(regmatches(x, gregexpr("(?<=td_n\">)[0-9]+", x, perl = TRUE))[[1]])
  }
  tables <- strsplit(html, "<table", fixed = TRUE)[[1]][-1]
  for (i in 1:2) {
    sub <- efc$c161sex == i
    ref <- tab_xtab(
      efc$e42dep[sub], efc$c172code[sub],
      show.row.prc = TRUE, use.viewer = FALSE
    )
    expect_equal(counts(tables[i]), counts(ref$page.content))
    # the last cell is the total N of the subgroup
    expect_equal(tail(counts(tables[i]), 1), sum(table(efc$e42dep[sub], efc$c172code[sub])))
  }
})

test_that("tab_xtab() rejects a numeric variable with value labels as weights (#97)", {
  x <- c(1, 1, 2, 2)
  y <- c(1, 2, 1, 2)
  w <- structure(c(1, 2, 1, 2), labels = c(Male = 1, Female = 2))
  expect_error(tab_xtab(x, y, w), regexp = "group_by", fixed = TRUE)
  expect_s3_class(tab_xtab(x, y, weight.by = c(1, 2, 1, 2)), "sjTable")
})
