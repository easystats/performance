skip_if_not_installed("fable")
skip_if_not_installed("fabletools")
skip_if_not_installed("tsibble")

test_that("model_performance.mdl_df", {
  suppressPackageStartupMessages(library(fable))
  m <- fabletools::model(
    tsibble::as_tsibble(USAccDeaths),
    ets = fable::ETS(value),
    snaive = fable::SNAIVE(value)
  )
  out <- model_performance(m)
  expect_s3_class(out, "performance_model")
  expect_identical(out$Model, c("ets", "snaive"))
  expect_true(all(c("AIC", "BIC", "RMSE", "MAE", "MAPE") %in% colnames(out)))
  # shared columns are taken from accuracy()
  acc <- as.data.frame(fabletools::accuracy(m))
  expect_equal(out$MAE, acc$MAE, tolerance = 1e-6)
  expect_equal(out$RMSE, acc$RMSE, tolerance = 1e-6)
  expect_equal(
    out$AIC[out$Model == "ets"],
    as.data.frame(fabletools::glance(m))$AIC[1],
    tolerance = 1e-6
  )
})

test_that("model_performance.mdl_df, keyed series", {
  suppressPackageStartupMessages(library(fable))
  a <- as.data.frame(tsibble::as_tsibble(USAccDeaths))
  d <- rbind(transform(a, g = "a"), transform(a, g = "b", value = value * 2))
  d <- tsibble::as_tsibble(d, key = g, index = index)
  out <- model_performance(fabletools::model(d, ets = fable::ETS(value)))
  expect_identical(nrow(out), 2L)
  expect_identical(out$g, c("a", "b"))
  expect_gt(out$RMSE[2], out$RMSE[1])
})

