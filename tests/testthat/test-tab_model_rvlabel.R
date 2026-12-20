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

# All rows of the table that contain a symbol, as list of cell texts
re_rows <- function(html, symbol) {
  rows <- regmatches(html, gregexpr("(?s)<tr>.*?</tr>", html, perl = TRUE))[[1]]
  rows <- rows[grepl(symbol, rows, fixed = TRUE)]
  lapply(rows, function(r) {
    cells <- regmatches(r, gregexpr("(?s)<td.*?</td>", r, perl = TRUE))[[1]]
    trimws(gsub("\\s+", " ", gsub("<[^>]*>", "", cells)))
  })
}

sleep_models <- function() {
  list(
    m1 = suppressMessages(lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)),
    m2 = suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy))
  )
}

test_that("match.re = FALSE does not change the output, #408", {
  m <- sleep_models()
  default <- suppressMessages(tab_model(m$m1, m$m2))
  explicit <- suppressMessages(tab_model(m$m1, m$m2, match.re = FALSE))
  expect_identical(explicit$knitr, default$knitr)
  expect_identical(explicit$page.content, default$page.content)
  expect_identical(explicit$page.style, default$page.style)
})

test_that("match.re aligns models with different random slopes, #408", {
  m <- sleep_models()
  vc1 <- lme4::VarCorr(m$m1)$Subject
  vc2 <- lme4::VarCorr(m$m2)$Subject
  out <- suppressMessages(tab_model(m$m1, m$m2, match.re = TRUE))

  tau00 <- re_rows(out$knitr, "&tau;<sub>00</sub>")
  expect_length(tau00, 1)
  expect_identical(tau00[[1]], c("&tau;00 Subject", sprintf("%.2f", vc1[1, 1]), sprintf("%.2f", vc2[1, 1])))

  # tau11 and rho01 exist only for the second model; empty cells are &nbsp;
  tau11 <- re_rows(out$knitr, "&tau;<sub>11</sub>")
  rho01 <- re_rows(out$knitr, "&rho;<sub>01</sub>")
  expect_length(tau11, 1)
  expect_length(rho01, 1)
  expect_identical(tau11[[1]][2:3], c("&nbsp;", sprintf("%.2f", vc2[2, 2])))
  expect_identical(rho01[[1]][2:3], c("&nbsp;", sprintf("%.2f", attr(vc2, "correlation")[2, 1])))
  expect_identical(tau11[[1]][1], "&tau;11 Subject.Days")

  # label is in the row label, wrapped in the rvlabel class, and not in the cells
  expect_match(
    out$page.content,
    "&tau;<sub>00</sub> <span class=\"rvlabel\"><sub>Subject</sub></span></td>",
    fixed = TRUE
  )
  expect_false(grepl("<sub>Subject</sub></span></td>\\s*<td[^>]*>[0-9.]+ <span", out$page.content))

  # rows without group label are unchanged
  sig <- re_rows(out$knitr, "&sigma;<sup>2</sup>")[[1]]
  expect_identical(sig[2:3], c(sprintf("%.2f", sigma(m$m1)^2), sprintf("%.2f", sigma(m$m2)^2)))
})

test_that("match.re matches by grouping factor, not by position, #408", {
  fit <- function(f) suppressMessages(lme4::lmer(f, lme4::Penicillin))
  p1 <- fit(diameter ~ 1 + (1 | plate) + (1 | sample))
  p2 <- fit(diameter ~ 1 + (1 | plate))
  p3 <- fit(diameter ~ 1 + (1 | sample))
  v1 <- lme4::VarCorr(p1)
  v2 <- lme4::VarCorr(p2)
  v3 <- lme4::VarCorr(p3)
  f2 <- function(x) sprintf("%.2f", x)

  # the plate variance of p2 is in the first position, the sample variance of
  # p3 is in the first position as well
  out <- suppressMessages(tab_model(p2, p1, p3, match.re = TRUE))
  tau00 <- re_rows(out$knitr, "&tau;<sub>00</sub>")
  expect_length(tau00, 2)
  expect_identical(tau00[[1]], c("&tau;00 plate", f2(v2$plate[1, 1]), f2(v1$plate[1, 1]), "&nbsp;"))
  expect_identical(tau00[[2]], c("&tau;00 sample", "&nbsp;", f2(v1$sample[1, 1]), f2(v3$sample[1, 1])))

  n <- re_rows(out$knitr, "N <span")
  expect_length(n, 2)
  expect_identical(n[[1]], c("N plate", "24", "24", "&nbsp;"))
  expect_identical(n[[2]], c("N sample", "&nbsp;", "6", "6"))

  # default: values of different groups share a row and the label is in the cell
  out <- suppressMessages(tab_model(p2, p3))
  tau00 <- re_rows(out$knitr, "&tau;<sub>00</sub>")
  expect_length(tau00, 1)
  expect_identical(tau00[[1]], c("&tau;00", paste(f2(v2$plate[1, 1]), "plate"), paste(f2(v3$sample[1, 1]), "sample")))

  # css.rvlabel applies to the row label
  out <- suppressMessages(tab_model(p1, p2, match.re = TRUE, CSS = list(css.rvlabel = "padding-left:1em;")))
  expect_match(out$knitr, "<span style=\"padding-left:1em;\"><sub>plate</sub></span>", fixed = TRUE)
})

test_that("match.re keeps all values if labels do not identify them, #408", {
  ss <- lme4::sleepstudy
  ss$Days2 <- ss$Days^2 / 10
  m1 <- suppressMessages(lme4::lmer(Reaction ~ Days + (Days | Subject), ss))
  m2 <- suppressWarnings(suppressMessages(lme4::lmer(Reaction ~ Days + Days2 + (Days + Days2 | Subject), ss)))
  r2 <- attr(lme4::VarCorr(m2)$Subject, "correlation")[c("Days", "Days2"), "(Intercept)"]
  out <- suppressMessages(tab_model(m1, m2, match.re = TRUE))
  # several slopes of one group give unnamed correlations: all of them are shown
  for (v in sprintf("%.2f", r2)) expect_match(out$page.content, paste0(">", v, "</td>"), fixed = TRUE)
})


test_that("match.re has no effect for a single model, #408", {
  m <- sleep_models()
  expect_identical(
    suppressMessages(tab_model(m$m2, match.re = TRUE))$page.content,
    suppressMessages(tab_model(m$m2))$page.content
  )
})
