# Runs the code chunks labelled `faq-*` of the vignettes and checks what the
# text of the vignettes states about them.

faq_env <- function(vignette, ...) {
  path <- file.path("..", "..", "vignettes", vignette)
  if (!file.exists(path)) {
    path <- system.file("doc", vignette, package = "sjPlot")
  }
  skip_if(!nzchar(path) || !file.exists(path), "vignette source not available")
  src <- readLines(path, warn = FALSE)
  starts <- grep("^```\\{r faq-", src)
  ends <- grep("^```\\s*$", src)
  # the vignettes attach these packages
  attached <- character()
  on.exit(for (entry in attached) detach(entry, character.only = TRUE, unload = FALSE), add = TRUE)
  for (pkg in c("ggplot2", "sjmisc")) {
    skip_if_not_installed(pkg)
    entry <- paste0("package:", pkg)
    if (!entry %in% search()) {
      suppressPackageStartupMessages(attachNamespace(pkg))
      attached <- c(attached, entry)
    }
  }
  # chunks that draw do so on a null device, so no Rplots.pdf is written
  grDevices::pdf(NULL)
  null_device <- grDevices::dev.cur()
  on.exit(if (null_device %in% grDevices::dev.list()) grDevices::dev.off(null_device), add = TRUE)
  env <- new.env(parent = globalenv())
  for (s in starts) {
    e <- ends[ends > s][1]
    eval(parse(text = src[(s + 1):(e - 1)]), envir = env)
  }
  env
}

reset_plot_state <- function(old_theme) {
  ggplot2::theme_set(old_theme)
  if (utils::packageVersion("ggplot2") >= "4.0.0") ggplot2::reset_geom_defaults()
}

test_that("custplot vignette: coefficient labels, limits, saving, ribbons (#745, #735, #843, #893)", {
  skip_on_cran()
  skip_if_not_installed("patchwork")
  skip_if_not_installed("ggeffects")
  old_theme <- ggplot2::theme_get()
  on.exit(reset_plot_state(old_theme), add = TRUE)
  env <- suppressWarnings(suppressMessages(faq_env("custplot.Rmd")))

  # #745
  labels <- ggplot2::ggplot_build(env$p_labels)$layout$panel_params[[1]]$y$get_labels()
  expect_identical(
    sort(labels),
    sort(c("Q1: Age", "Q2: Care hours", "Q3: Sex", "Q4: Education, level 2", "Q4: Education, level 3"))
  )

  # #735
  expect_s3_class(env$p_both, "patchwork")
  expect_identical(ggplot2::ggplot_build(env$p_lim1)$layout$panel_params[[1]]$x.range, c(-22, 22))
  expect_identical(ggplot2::ggplot_build(env$p_lim2)$layout$panel_params[[1]]$x.range, c(-4.4, 4.4))

  # #843
  expect_true(file.exists(env$plot_file))
  expect_identical(env$p_a$labels$title, "Care hours")
  expect_identical(env$p_b$labels$title, "Age")
  unlink(env$plot_file)

  # #893
  expect_identical(ggplot2::layer_data(env$p_ribbon, 2)$fill[1], "steelblue")
  expect_equal(ggplot2::layer_data(env$p_ribbon, 2)$alpha[1], 0.4)
  expect_identical(ggplot2::layer_data(env$p_ribbon, 1)$colour[1], "steelblue")
})


test_that("custplot vignette: three-way, overlay, breaks, slim plot data (#932, #662, #763, #761)", {
  skip_on_cran()
  # faq_env() runs all faq chunks of custplot.Rmd, including the patchwork chunks
  skip_if_not_installed("patchwork")
  skip_if_not_installed("ggeffects")
  old_theme <- ggplot2::theme_get()
  on.exit(reset_plot_state(old_theme), add = TRUE)
  env <- suppressWarnings(suppressMessages(faq_env("custplot.Rmd")))

  # #932: four combinations in one panel, no facets
  expect_identical(sort(unique(env$pred3$combination)), sort(c(
    "age_z = -1, age2_z = -1", "age_z = -1, age2_z = 1",
    "age_z = 1, age2_z = -1", "age_z = 1, age2_z = 1"
  )))
  expect_length(unique(ggplot2::ggplot_build(env$p3)$data[[2]]$group), 4)
  expect_s3_class(env$p3$facet, "FacetNull")

  # #662: intercepts and slopes of each group on the same rows
  expect_identical(sort(unique(env$est$group)), c("4", "6", "8"))
  expect_identical(sort(unique(env$est$parameter)), c("Intercept", "Slope of wt"))
  expect_equal(
    env$est$estimate[env$est$parameter == "Slope of wt" & env$est$group == "6"],
    unname(coef(env$m_over)["cyl_f6:wt"]),
    tolerance = 1e-8
  )
  expect_length(unique(round(ggplot2::ggplot_build(env$p_over)$data[[1]]$y)), 3)

  # #763
  scale_x <- ggplot2::ggplot_build(env$p_breaks)$layout$panel_scales_x[[1]]
  expect_equal(scale_x$get_breaks(), c(2, 3, 4, 5), tolerance = 1e-8)
  expect_identical(env$p_breaks$scales$get_scales("x")$expand, c(0, 0))

  # #761: the saved predictions plot without the model
  expect_s3_class(env$p_slim, "ggplot")
  expect_equal(
    ggplot2::layer_data(env$p_slim, 1)$y,
    ggplot2::layer_data(plot(env$pred_small), 1)$y,
    tolerance = 1e-8
  )
  unlink(env$slim_file)

  # #761: the coefficient plot holds the model, its saved drawing holds no
  # environment and is small. In this harness, the formula environment of the
  # model holds all chunk objects, so the model and the plot serialize to about
  # the same size, and the drawing is compared with the plot.
  count_env <- function(x) {
    n <- 0L
    invisible(serialize(x, NULL, refhook = function(e) {
      n <<- n + 1L
      NULL
    }))
    n
  }
  drawing <- readRDS(env$grob_file)
  expect_s3_class(drawing, "gtable")
  expect_identical(env$p_coef$plot_env$model, env$m_ribbon)
  expect_gt(count_env(env$p_coef), 0L)
  expect_identical(count_env(drawing), 0L)
  expect_lt(length(serialize(drawing, NULL)), length(serialize(env$p_coef, NULL)) / 10)
  unlink(env$grob_file)
})


test_that("plot_marginal_effects vignette: interaction slopes and transformed outcomes (#934, #943)", {
  skip_on_cran()
  skip_if_not_installed("ggeffects")
  env <- suppressWarnings(suppressMessages(faq_env("plot_marginal_effects.Rmd")))

  # #934: slopes from coefficients equal slopes from predictions
  expect_equal(unname(env$slopes_coef), unname(env$slopes_pred), tolerance = 1e-6)
  expect_equal(unname(env$slopes_coef["am = 1"]), unname(sum(coef(env$m_int)[c("wt", "wt:am")])), tolerance = 1e-8)

  # #943: predictions are on the original scale of y
  expected <- predict(env$m_sqrt, data.frame(x = c(-1, 0, 1)))^2
  expect_equal(env$p_sqrt$data$predicted, unname(expected), tolerance = 1e-6)
})

test_that("plot_marginal_effects vignette: scaled predictors (#851)", {
  skip_on_cran()
  skip_if_not_installed("ggeffects")
  env <- suppressWarnings(suppressMessages(faq_env("plot_marginal_effects.Rmd")))
  mf <- stats::model.frame(env$m_copy)

  # a function in brackets is applied to the sorted unique values, and the
  # predictions are computed at the results
  pr_exp <- ggeffects::ggpredict(env$m_copy, terms = "c12hour_z [exp]")
  expect_equal(pr_exp$x, exp(sort(unique(mf$c12hour_z))), tolerance = 1e-8)
  nd <- data.frame(c12hour_z = pr_exp$x, c161sex = mean(mf$c161sex))
  expect_equal(unname(pr_exp$predicted), unname(stats::predict(env$m_copy, nd)), tolerance = 1e-8)

  # scale() in the formula: predictions for hours in original units equal those
  # of the model with the scaled copy at the same hours
  at_hours <- c(0, 50, 100)
  pr_hours <- ggeffects::ggpredict(env$m_scaled, terms = "c12hour [0, 50, 100]")
  expect_equal(pr_hours$x, at_hours)
  nd <- data.frame(c12hour_z = (at_hours - env$z_center) / env$z_scale, c161sex = mean(mf$c161sex))
  expect_equal(unname(pr_hours$predicted), unname(stats::predict(env$m_copy, nd)), tolerance = 1e-8)
  expect_gt(max(ggplot2::layer_data(env$p_scaled, 1)$x), 100)

  # the breaks of the plot of the scaled copy are at the scaled values of the hours
  breaks <- ggplot2::ggplot_build(env$p_copy)$layout$panel_params[[1]]$x$get_breaks()
  shown <- !is.na(breaks)
  expect_gte(sum(shown), 3)
  expect_equal(breaks[shown] * env$z_scale + env$z_center, env$hours[shown], tolerance = 1e-8)
})


test_that("plot_model_estimates vignette: p-values of rlm models (#942)", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  env <- suppressWarnings(suppressMessages(faq_env("plot_model_estimates.Rmd")))
  expect_equal(unname(env$mp_rlm$p), unname(env$p_wald), tolerance = 1e-6)
  dat <- get_model_data(env$m_rlm, type = "est")
  expect_true(all(c("p.value", "p.stars") %in% names(dat)))
  expect_equal(dat$p.value[match("wt", dat$term)], unname(env$p_wald["wt"]), tolerance = 1e-6)
})


test_that("plot_marginal_effects vignette: log-transformed outcomes (#835, #967)", {
  skip_on_cran()
  skip_if_not_installed("ggeffects")
  env <- suppressWarnings(suppressMessages(faq_env("plot_marginal_effects.Rmd")))
  d <- env$d_log

  # #835: back-transformed intervals, own colors, level order of the factor
  pg <- env$p_log_group$data
  expected <- predict(env$m_log, data.frame(group = levels(d$group), x = mean(d$x)), interval = "confidence")
  expect_equal(unname(pg$predicted), unname(exp(expected[, "fit"])), tolerance = 1e-6)
  expect_equal(unname(pg$conf.low), unname(exp(expected[, "lwr"])), tolerance = 1e-6)
  expect_equal(unname(pg$conf.high), unname(exp(expected[, "upr"])), tolerance = 1e-6)
  expect_identical(
    ggplot2::ggplot_build(env$p_log_group)$layout$panel_params[[1]]$x$get_labels(),
    c("c", "b", "a")
  )
  expect_setequal(unique(ggplot2::layer_data(env$p_log, 1)$colour), c("red", "blue", "darkgreen"))

  # #967: transformation in a data column versus in the formula
  expect_equal(env$pred_col$predicted_original, env$p_log_group$data$predicted, tolerance = 1e-6)
  expect_equal(env$pred_col$conf.low_original, env$p_log_group$data$conf.low, tolerance = 1e-6)
  expect_equal(env$pred_col$conf.high_original, env$p_log_group$data$conf.high, tolerance = 1e-6)
  expect_false(isTRUE(all.equal(env$pred_col$predicted, env$p_log_group$data$predicted)))
  expect_equal(env$pred_off$predicted_original, env$pred_off_formula$predicted, tolerance = 1e-6)
})


test_that("log-transformed geeglm models back-transform the intervals (#835)", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  skip_if_not_installed("ggeffects")
  set.seed(1)
  d <- data.frame(
    id = factor(rep(1:30, each = 4)),
    presa = factor(sample(c("a", "b", "c"), 120, replace = TRUE)),
    x = rnorm(120)
  )
  d$y <- exp(1 + 0.4 * (d$presa == "b") + 0.2 * d$x + rnorm(30)[d$id] * 0.3 + rnorm(120, sd = 0.3))
  m <- geepack::geeglm(log(y) ~ presa + x, data = d, id = id, corstr = "exchangeable")
  p <- suppressMessages(
    plot_model(m, type = "pred", terms = c("x [-1, 1]", "presa"), colors = c("red", "blue", "green"))
  )
  expect_setequal(unique(ggplot2::layer_data(p, 1)$colour), c("red", "blue", "green"))
  pd <- p$data
  est <- coef(m)
  expect_equal(pd$predicted[pd$group == "a" & pd$x == 1], unname(exp(est["(Intercept)"] + est["x"])), tolerance = 1e-6)
  expect_true(all(pd$conf.low < pd$predicted & pd$predicted < pd$conf.high))
  expect_true(all(pd$conf.low > 0))
})


test_that("tab_bayes vignette: tab_model() reports variances for brms models (#935)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("brms")
  skip_if_not_installed("httr2")
  m3 <- tryCatch(insight::download_model("brms_mixed_1"), error = function(e) NULL)
  skip_if(is.null(m3), "model could not be downloaded")
  tab <- tab_model(m3, file = tempfile(fileext = ".html"))
  expect_match(tab$knitr, "&sigma;", fixed = TRUE)
  expect_match(tab$knitr, "&tau;", fixed = TRUE)
  expect_no_match(tab$knitr, "SD (Intercept", fixed = TRUE)
  # #935: bpe = "mean" shows the posterior means of summary()
  tab_mean <- tab_model(m3, bpe = "mean", file = tempfile(fileext = ".html"))
  expect_match(tab_mean$knitr, sprintf("%.2f", brms::fixef(m3)["Intercept", "Estimate"]), fixed = TRUE)
  mp <- parameters::model_parameters(m3, effects = "all")
  expect_true("sd_cyl__Intercept" %in% mp$Parameter)
})
