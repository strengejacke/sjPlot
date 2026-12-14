skip_on_cran()
skip_if_not_installed("sjmisc")

data(efc, package = "sjmisc")
m1 <- lm(barthtot ~ c160age + c12hour, data = efc)
m2 <- lm(neg_c_7 ~ c160age + c12hour, data = efc)

text_params <- function(p) {
  layer <- Filter(function(l) inherits(l$geom, "GeomText"), p$layers)[[1]]
  layer$aes_params
}

test_that("plot_models() keeps the default value label offset", {
  p <- plot_models(m1, m2, show.values = TRUE, spacing = 0.4)
  expect_equal(text_params(p)$hjust, -0.1)
  expect_equal(text_params(p)$vjust, -0.6)
})

test_that("plot_models() value.hjust and value.vjust move the value labels", {
  p <- plot_models(m1, m2, show.values = TRUE, value.hjust = 0.2, value.vjust = 0.3)
  expect_equal(text_params(p)$hjust, -0.2)
  expect_equal(text_params(p)$vjust, -0.3)
  p <- plot_models(m1, m2, show.values = TRUE, spacing = 0.4, value.hjust = 0.5)
  expect_equal(text_params(p)$hjust, -0.5)
  expect_equal(text_params(p)$vjust, -0.6)
})
