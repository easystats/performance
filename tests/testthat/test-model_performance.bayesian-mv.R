skip_on_cran()
skip_if_not_installed("brms")
skip_if_not_installed("rstantools")
skip_if_not_installed("curl")
skip_if_offline()
skip_if_not_installed("httr2")

test_that("model_performance() for multivariate brms models", {
  model <- insight::download_model("brms_mv_1")
  skip_if(is.null(model))

  perf <- suppressWarnings(model_performance(model))
  r2 <- unclass(r2_bayes(model))
  expect_identical(perf$Response, c("cyl", "gear", "carb"))
  expect_equal(
    perf$R2,
    unname(r2[c("cyl.R2_Bayes", "gear.R2_Bayes", "carb.R2_Bayes")]),
    tolerance = 1e-6
  )
  # LOOIC refers to the joint model
  expect_length(unique(perf$LOOIC), 1L)
})

test_that("model_performance() for multivariate mixed brms models", {
  model <- insight::download_model("brms_mv_2")
  skip_if(is.null(model))

  perf <- suppressWarnings(model_performance(model))
  r2 <- unclass(r2_bayes(model))
  expect_identical(perf$Response, c("mpg", "wt"))
  expect_equal(
    perf$R2,
    unname(r2[c("mpg.R2_Bayes", "wt.R2_Bayes")]),
    tolerance = 1e-6
  )
  expect_equal(
    perf$R2_marginal,
    unname(r2[c("mpg.R2_Bayes_marginal", "wt.R2_Bayes_marginal")]),
    tolerance = 1e-6
  )
})
