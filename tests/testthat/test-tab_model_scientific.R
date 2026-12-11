test_that("tab_model can show small estimates in scientific notation", {
  data <- transform(mtcars, weight = wt * 1e7)
  model <- stats::lm(mpg ~ weight, data = data)

  decimal <- tab_model(model, show.se = TRUE)
  expect_match(decimal$page.content, ">&#45;0.00</td>", fixed = TRUE)

  scientific <- tab_model(
    model,
    scientific.notation = TRUE,
    show.se = TRUE,
    minus.sign = "NEG",
    ci.hyphen = " / "
  )
  expect_match(scientific$page.content, ">NEG5.34e-07</td>", fixed = TRUE)
  expect_match(scientific$page.content, ">5.59e-08</td>", fixed = TRUE)
  expect_match(scientific$page.content, ">NEG6.49e-07 / NEG4.20e-07</td>", fixed = TRUE)
  expect_match(scientific$page.content, "<strong>&lt;0.001</strong>", fixed = TRUE)

  stars <- tab_model(model, scientific.notation = TRUE, p.style = "stars")
  expect_match(stars$page.content, ">&#45;5.34e-07 <sup>***</sup></td>", fixed = TRUE)
})
