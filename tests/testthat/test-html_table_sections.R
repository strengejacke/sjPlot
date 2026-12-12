# every table row must be inside <thead> or <tbody>
rows_outside_sections <- function(html) {
  html <- gsub("(?s)<thead>.*?</thead>", "", html, perl = TRUE)
  html <- gsub("(?s)<tbody>.*?</tbody>", "", html, perl = TRUE)
  lengths(regmatches(html, gregexpr("<tr>", html, fixed = TRUE)))
}

count_tag <- function(html, tag) {
  lengths(regmatches(html, gregexpr(tag, html, fixed = TRUE)))
}

header_rows <- function(html) {
  head <- regmatches(html, regexpr("(?s)<thead>.*?</thead>", html, perl = TRUE))
  count_tag(head, "<tr>")
}

test_that("html_table_sections wraps header rows and keeps the other markup", {
  x <- "<table>\n<caption>c</caption>\n<tr><th>a</th></tr>\n<tr><td>1</td></tr>\n<tr><td>2</td></tr>\n</table>\n<p>x</p>"
  out <- html_table_sections(x, 1)
  expect_identical(gsub("</?(thead|tbody)>\n?", "", out), x)
  expect_match(out, "<caption>c</caption>\n<thead>\n<tr><th>a</th></tr>\n</thead>\n<tbody>", fixed = TRUE)
  expect_match(out, "</tbody>\n</table>\n<p>x</p>", fixed = TRUE)
  expect_identical(html_table_sections(x, 0), x)
  expect_identical(html_table_sections("no table", 1), "no table")
})

test_that("tab_df and tab_dfs use thead and tbody", {
  out <- tab_df(iris[1:3, ])
  for (i in c("page.content", "page.complete", "knitr")) {
    expect_identical(count_tag(out[[i]], "<thead>"), 1L)
    expect_identical(count_tag(out[[i]], "<tbody>"), 1L)
    expect_identical(rows_outside_sections(out[[i]]), 0L)
    expect_identical(header_rows(out[[i]]), 1L)
  }
  out <- tab_dfs(list(iris[1:3, ], mtcars[1:3, 1:3]))
  expect_identical(count_tag(out$page.content, "<thead>"), 2L)
  expect_identical(rows_outside_sections(out$page.content), 0L)
  out <- tab_df(iris[1:3, ], show.header = FALSE)
  expect_identical(count_tag(out$page.content, "<thead>"), 0L)
})

test_that("tab_model uses thead and tbody", {
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(hp ~ wt, data = mtcars)
  out <- tab_model(m1, dv.labels = "")
  expect_identical(header_rows(out$page.content), 1L)
  expect_identical(rows_outside_sections(out$knitr), 0L)
  out <- tab_model(m1, m2, dv.labels = c("A", "B"))
  expect_identical(header_rows(out$page.content), 2L)
  expect_identical(rows_outside_sections(out$page.content), 0L)
  expect_identical(count_tag(out$page.content, "<tbody>"), 1L)
})

test_that("other table functions use thead and tbody", {
  skip_if_not_installed("sjmisc")
  data(efc, package = "sjmisc")
  outs <- list(
    xtab = list(tab_xtab(efc$e42dep, efc$e16sex), 2L),
    corr = list(tab_corr(efc[, 1:4]), 1L),
    stackfrq = list(tab_stackfrq(efc[, 6:8]), 1L),
    view_df = list(view_df(efc[, 1:5]), 1L)
  )
  for (i in names(outs)) {
    for (j in c("page.content", "page.complete", "knitr")) {
      html <- outs[[i]][[1]][[j]]
      expect_identical(count_tag(html, "<thead>"), 1L, info = paste(i, j))
      expect_identical(rows_outside_sections(html), 0L, info = paste(i, j))
      expect_identical(header_rows(html), outs[[i]][[2]], info = paste(i, j))
    }
  }
})

test_that("table functions write balanced row and cell tags", {
  skip_if_not_installed("sjmisc")
  data(efc, package = "sjmisc")
  m <- lm(mpg ~ wt, data = mtcars)
  outs <- list(
    tab_df = tab_df(iris[1:3, ]),
    tab_model = tab_model(m),
    xtab = tab_xtab(efc$e42dep, efc$e16sex),
    xtab_nosummary = tab_xtab(efc$e42dep, efc$e16sex, show.summary = FALSE),
    corr = tab_corr(efc[, 1:4]),
    stackfrq = tab_stackfrq(efc[, 6:8]),
    view_df = view_df(efc[, 1:5])
  )
  for (i in names(outs)) {
    for (j in c("page.content", "page.complete", "knitr")) {
      html <- outs[[i]][[j]]
      info <- paste(i, j)
      expect_identical(count_tag(html, "<tr>"), count_tag(html, "</tr>"), info = info)
      expect_identical(count_tag(html, "<td"), count_tag(html, "</td>"), info = info)
      expect_identical(count_tag(html, "<thead>"), count_tag(html, "</thead>"), info = info)
      expect_identical(count_tag(html, "<tbody>"), count_tag(html, "</tbody>"), info = info)
    }
  }
})
