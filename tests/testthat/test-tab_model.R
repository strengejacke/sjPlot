.runThisTest <- Sys.getenv("RunAllsjPlotTests") == "yes"

if (suppressWarnings(
  require("testthat") &&
  require("sjPlot") &&
  require("sjlabelled") &&
  require("haven") &&
  require("sjmisc") &&
  require("lme4") &&
  require("glmmTMB") &&
  interactive()
)) {

  data(sleepstudy)
  data(Salamanders)
  data(iris)
  data(efc)

  efc <- to_factor(efc, e42dep, c172code, c161sex)

  m1 <- lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy, REML = FALSE)
  m2 <- lmer(Sepal.Length ~ Sepal.Width + Petal.Length + (1 | Species), data = iris)
  m3 <- lm(neg_c_7 ~ e42dep + barthtot + c161sex, data = efc)

  m4 <- glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~ spp + mined,
    family = truncated_nbinom2,
    Salamanders
  )

  test_that("tab_model", {
    p <- tab_model(m1, m2, m3)
  })

  test_that("tab_model", {
    tab_model(m1, m2, m3, m4)
  })

  test_that("tab_model, check shows", {
    p <- tab_model(m1, m2, m3, show.intercept = FALSE, show.fstat = TRUE, show.se = TRUE)
    p <- tab_model(m1, m2, m3, show.intercept = FALSE, show.fstat = TRUE, show.se = TRUE, show.ci = FALSE, show.df = TRUE, p.val = "kr")
  })

  test_that("tab_model, check terms", {
    p <- tab_model(m1, m2, m3, show.intercept = FALSE, show.fstat = TRUE, show.se = TRUE, terms = c("Days", "Sepal.Width", "c161sex2", "barthtot"))
    p <- tab_model(m1, m2, m3, show.intercept = FALSE, show.fstat = TRUE, show.se = TRUE, show.ci = FALSE, show.df = TRUE, p.val = "kr", rm.terms = c("Days", "Sepal.Width", "c161sex2", "barthtot"))
    p <- tab_model(m1, m2, m3, show.intercept = FALSE, show.fstat = TRUE, show.se = TRUE, show.ci = FALSE, show.df = TRUE, rm.terms = c("Sepal.Width", "c161sex2", "barthtot"))
  })

  test_that("tab_model, std", {
    p <- tab_model(m1, show.std = "std")
    p <- tab_model(m1, show.std = "std2")
    p <- tab_model(m2, show.std = "std")
    p <- tab_model(m2, show.std = "std2")
    p <- tab_model(m1, m2, show.std = "std")
    p <- tab_model(m1, m2, m3, show.std = "std")
    p <- tab_model(m1, m2, m3, show.std = "std2")
  })

  if (.runThisTest) {

    if (suppressWarnings(
      require("testthat") &&
      require("rstanarm") &&
      require("sjPlot") &&
      require("lme4")
    )) {

      # fit linear model
      data(sleepstudy)
      sleepstudy$age <- round(runif(nrow(sleepstudy), min = 20, max = 60))
      sleepstudy$Rdicho <- dicho(sleepstudy$Reaction)

      m1 <- stan_glmer(
        Reaction ~ Days + age + (1 | Subject),
        data = sleepstudy, QR = TRUE,
        # this next line is only to keep the example small in size!
        chains = 2, cores = 1, seed = 12345, iter = 500
      )

      m2 <- stan_glmer(
        Rdicho ~ Days + age + (1 | Subject),
        data = sleepstudy, QR = TRUE,
        family = binomial,
        chains = 2, iter = 500
      )

      test_that("tab_model, rstan", {
        p <- tab_model(m1)
        p <- tab_model(m2)
        p <- tab_model(m1, m2)
        p <- tab_model(m1, m2, show.ci50 = FALSE)
        p <- tab_model(m1, m2, col.order = c("ci.outer", "ci.inner", "est"))
        p <- tab_model(m1, m2, bpe = "mean")
      })
    }
  }
}

test_that("tab_model saves files without printing the returned table", {
  model <- lm(mpg ~ wt, data = mtcars)
  files <- c(tempfile(fileext = ".html"), tempfile(fileext = ".html"))
  on.exit(unlink(files), add = TRUE)

  results <- lapply(files, function(path) {
    withVisible(tab_model(model, file = path))
  })

  expect_true(all(file.exists(files)))
  for (i in seq_along(files)) {
    expect_s3_class(results[[i]]$value, "sjTable")
    expect_identical(results[[i]]$value$file, files[i])
    expect_true(results[[i]]$visible)
    expect_match(paste(readLines(files[i]), collapse = "\n"), "<table[ >]")
  }
  expect_true(withVisible(tab_model(model))$visible)
})

test_that("tab_model leaves console and connection output to printing", {
  model <- lm(mpg ~ wt, data = mtcars)
  expect_output(table <- tab_model(model, file = ""), NA)
  expect_output(print(table), "<table[ >]")

  connection <- textConnection("html", open = "w", local = TRUE)
  on.exit(close(connection), add = TRUE)
  table <- tab_model(model, file = connection)
  expect_length(textConnectionValue(connection), 0L)
  print(table)
  expect_match(paste(textConnectionValue(connection), collapse = "\n"), "<table[ >]")
})

test_that("tab_model uses string.re as heading of the random effects section", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  tab <- tab_model(m, show.re.var = TRUE)
  expect_true(grepl(">Random Effects<", tab$page.content, fixed = TRUE))
  tab <- tab_model(m, show.re.var = TRUE, string.re = "Varying Effects")
  expect_true(grepl(">Varying Effects<", tab$page.content, fixed = TRUE))
  expect_false(grepl("Random Effects", tab$page.content, fixed = TRUE))
  tab <- tab_model(m, show.re.var = TRUE, strings = c(re = "Group Effects"))
  expect_true(grepl(">Group Effects<", tab$page.content, fixed = TRUE))
})
