skip_on_cran()
skip_if_not_installed("lme4")

# Remove tags and collapse white space of a random effect row of the table
re_cells <- function(html, symbol) {
  rows <- regmatches(html, gregexpr("(?s)<tr>.*?</tr>", html, perl = TRUE))[[1]]
  re_row <- rows[grepl(symbol, rows, fixed = TRUE)][1]
  cells <- regmatches(re_row, gregexpr("(?s)<td.*?</td>", re_row, perl = TRUE))[[1]]
  trimws(gsub("\\s+", " ", gsub("<[^>]*>", "", cells)))
}

test_that("labels of random effect variances can be separated from the values, #408", {
  m1 <- suppressMessages(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy))
  m2 <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy))
  v1 <- sprintf("%.2f", lme4::VarCorr(m1)$Subject[1, 1])
  v2 <- sprintf("%.2f", lme4::VarCorr(m2)$Subject[1, 1])

  out <- suppressMessages(tab_model(m1, m2))

  # default: value and label share one cell, text is unchanged
  expect_identical(re_cells(out$knitr, "&tau;<sub>00</sub>")[-1], c(paste(v1, "Subject"), paste(v2, "Subject")))

  # the label has its own class, empty by default
  expect_match(out$knitr, "<span style=\"\"><sub>Subject</sub></span>", fixed = TRUE)
  expect_match(out$page.style, ".rvlabel {  }", fixed = TRUE)

  # padding is added via the CSS argument, in inline styles and in the style block
  out <- suppressMessages(tab_model(m1, m2, CSS = list(css.rvlabel = "padding-left:1em;")))
  expect_match(out$knitr, "<span style=\"padding-left:1em;\"><sub>Subject</sub></span>", fixed = TRUE)
  expect_match(out$page.style, ".rvlabel { padding-left:1em; }", fixed = TRUE)
  expect_match(out$page.content, "<span class=\"rvlabel\"><sub>Subject</sub></span>", fixed = TRUE)

  # "+" adds to the default
  out <- suppressMessages(tab_model(m1, m2, CSS = list(css.rvlabel = "+font-style:italic;")))
  expect_match(out$knitr, "<span style=\"font-style:italic;\"><sub>Subject</sub></span>", fixed = TRUE)
})
