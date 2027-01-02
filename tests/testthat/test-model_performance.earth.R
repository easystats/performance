test_that("model_performance() and r2() support earth models", {
  skip_if_not_installed("earth")
  m <- earth::earth(Volume ~ ., data = trees)

  out <- model_performance(m)
  expect_s3_class(out, "performance_model")
  expect_named(out, c("GCV", "RSS", "R2", "R2_GCV", "RMSE"))
  expect_equal(out$R2, m$rsq, ignore_attr = TRUE)
  expect_equal(out$GCV, m$gcv, ignore_attr = TRUE)
  expect_equal(out$RMSE, sqrt(m$rss / nrow(trees)), ignore_attr = TRUE)

  out <- model_performance(m, metrics = c("R2", "RMSE"))
  expect_named(out, c("R2", "RMSE"))
  expect_warning(model_performance(m, metrics = "foo"), "no valid metric")

  out <- r2(m)
  expect_s3_class(out, "r2_generic")
  expect_equal(out$R2, c(R2 = m$rsq), ignore_attr = TRUE)
  expect_equal(out$R2_GCV, c(`GCV R2` = m$grsq), ignore_attr = TRUE)

  m2 <- earth::earth(cbind(mpg, disp) ~ wt + hp, data = mtcars)
  expect_error(model_performance(m2), "more than one response")
  expect_error(r2(m2), "more than one response")
})

test_that("model_performance() supports StepReg objects", {
  skip_if_not_installed("StepReg")
  fit <- suppressMessages(StepReg::stepwise(
    mpg ~ .,
    data = mtcars,
    type = "linear",
    strategy = c("forward", "backward"),
    metric = c("AIC", "BIC")
  ))
  out <- model_performance(fit)
  expect_s3_class(out, "performance_model")
  expect_identical(out$Strategy, c("forward", "forward", "backward", "backward"))
  expect_identical(out$Metric, c("AIC", "BIC", "AIC", "BIC"))
  expect_equal(
    out$AIC[1],
    AIC(fit$forward$AIC),
    ignore_attr = TRUE
  )
})
