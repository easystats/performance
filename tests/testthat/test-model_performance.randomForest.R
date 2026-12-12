skip_if_not_installed("randomForest")

test_that("model_performance.randomForest", {
  set.seed(123)
  m <- randomForest::randomForest(mpg ~ ., data = mtcars)
  out <- model_performance(m)
  expect_s3_class(out, "performance_model")
  expect_named(out, c("R2", "RMSE", "MSE", "MAE"))
  # R2 equals the out-of-bag "% Var explained" of randomForest
  expect_equal(out$R2, m$rsq[length(m$rsq)], tolerance = 1e-6)
  expect_equal(out$MSE, m$mse[length(m$mse)], tolerance = 1e-6)
  expect_equal(out$RMSE, sqrt(out$MSE), tolerance = 1e-6)

  out2 <- model_performance(m, metrics = c("rmse", "R2"))
  expect_named(out2, c("RMSE", "R2"))
  expect_error(model_performance(m, metrics = "AIC"), regexp = "should be one of")
})

test_that("model_performance.randomForest, classification is not supported", {
  set.seed(123)
  m <- randomForest::randomForest(Species ~ ., data = iris)
  expect_error(model_performance(m), regexp = "regression")
})
