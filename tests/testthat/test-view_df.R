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

test_that("view_df aligns counts and percentages with labelled values", {
  data <- data.frame(score = c(0, 0, 1, 3, 3, 3), weight = c(1, 2, 4, 1, 2, 3))
  attr(data$score, "labels") <- c(two = 2L, one = 1L, five = 5L)

  result <- view_df(
    data,
    weight.by = weight,
    show.frq = TRUE,
    show.prc = TRUE,
    show.wtd.frq = TRUE,
    show.wtd.prc = TRUE,
    use.viewer = FALSE
  )

  expected <- paste0(
    '<td class="tdata">',
    c("1<br>2<br>5", "one<br>two<br>five", "1<br>0<br>0", "16.67<br>0.00<br>0.00",
      "4<br>0<br>0", "30.77<br>0.00<br>0.00"),
    "</td>",
    collapse = "\n"
  )
  expect_match(result$page.content, expected, fixed = TRUE)

  truncated <- view_df(data, show.frq = TRUE, max.len = 2, use.viewer = FALSE)
  expect_match(truncated$page.content, '<td class="tdata">1<br>0</td>', fixed = TRUE)
})
