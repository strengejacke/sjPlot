test_that("view_df can include all-missing columns", {
  data <- data.frame(zeta = c(1, NA), beta = rep(NA_real_, 2), alpha = rep(NA_integer_, 2))
  attr(data$alpha, "labels") <- c(one = 1L, two = 2L)

  result <- view_df(
    data,
    show.all.na = TRUE,
    show.na = TRUE,
    show.frq = TRUE,
    sort.by.name = TRUE,
    use.viewer = FALSE
  )

  expect_match(result$page.content, ">alpha</td>", fixed = TRUE)
  expect_match(result$page.content, ">beta</td>", fixed = TRUE)
  expect_match(result$page.content, ">2 (100.00%)</td>", fixed = TRUE)
  expect_match(result$page.content, ">one<br>two</td>", fixed = TRUE)
  expect_false(grepl("Inf", result$page.content, fixed = TRUE))
  expect_false(grepl("><NA></td>", result$page.content, fixed = TRUE))
})

test_that("view_df omits all-missing columns by default", {
  data <- data.frame(empty = rep(NA_real_, 2))

  expect_message(
    invisible(capture.output(result <- view_df(data, verbose = TRUE, use.viewer = FALSE))),
    "variables have only missing values"
  )
  expect_false(grepl("<td ", result$page.content, fixed = TRUE))
})

test_that("view_df preserves labels while applying inline table styles", {
  data <- data.frame(group = c("a", "b"), march = 1:2, stringsAsFactors = FALSE)
  attr(data$march, "label") <- "Search in March class=tdata"
  attr(data$march, "labels") <- c(March = 1L, April = 2L)
  comment(data$march) <- "March class=thead"

  result <- view_df(data, show.values = FALSE, use.viewer = FALSE)

  expect_match(result$knitr, ">Search in March class=tdata</td>", fixed = TRUE)
  expect_match(result$knitr, ">March<br>April</td>", fixed = TRUE)
  expect_match(result$knitr, 'title="March class=thead">march</td>', fixed = TRUE)
  expect_match(result$knitr, 'background-color:#eeeeee"', fixed = TRUE)
  expect_match(result$page.content, '<td class="tdata arc"', fixed = TRUE)
})

test_that("view_df honors custom inline styles for striped and omitted cells", {
  data <- data.frame(id = 1:2)
  data$group <- list("a", "b")
  result <- view_df(
    data,
    show.na = TRUE,
    CSS = list(css.tdata = "padding:1px;", css.arc = "background-color:blue;", css.omit = "color:red;"),
    use.viewer = FALSE
  )

  expect_match(result$knitr, '<td style="padding:1px;">', fixed = TRUE)
  expect_match(result$knitr, '<td style="padding:1px; background-color:blue;">', fixed = TRUE)
  expect_match(result$knitr, '<span style="color:red;"', fixed = TRUE)
})
