test_that("tab_xtab shows adjusted standardized residuals", {
  skip_if_not_installed("sjstats")
  tab <- table(mtcars$cyl, mtcars$gear)
  ref <- suppressWarnings(stats::chisq.test(tab, correct = FALSE)$stdres)

  out <- suppressWarnings(tab_xtab(mtcars$cyl, mtcars$gear, show.std.res = TRUE, show.summary = FALSE))
  cells <- regmatches(out$page.content, gregexpr("class=\"td_sr\">[-0-9.]+<", out$page.content))[[1]]
  vals <- as.numeric(gsub("[^-0-9.]", "", cells))
  expect_equal(vals, round(as.vector(t(ref)), 2))

  out <- suppressWarnings(tab_xtab(mtcars$cyl, mtcars$gear, show.summary = FALSE))
  expect_false(grepl("td_sr", out$page.content, fixed = TRUE))
})
