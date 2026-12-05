test_that("model_performance.lm", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  expect_equal(model_performance(model)$R2, 0.830, tolerance = 0.01)
  expect_named(
    model_performance(model),
    c("AIC", "AICc", "BIC", "R2", "R2_adjusted", "RMSE", "Sigma")
  )
})

test_that("model_performance reports an explicitly requested overall F test", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  expected <- summary(model)$fstatistic
  out <- model_performance(model, metrics = c("R2", "F"))

  expect_named(out, c("R2", "F", "F_df", "F_df_residual", "p_F"))
  expect_identical(out$F, expected[["value"]])
  expect_identical(out$F_df, expected[["numdf"]])
  expect_identical(out$F_df_residual, expected[["dendf"]])
  expect_identical(
    out$p_F,
    stats::pf(expected[1], expected[2], expected[3], lower.tail = FALSE)[[1]]
  )
  expect_false("F" %in% names(model_performance(model, metrics = "common")))
})

test_that("model_performance marks an undefined F test for intercept-only models", {
  model <- lm(mpg ~ 1, data = mtcars)
  out <- model_performance(model, metrics = "F")

  expect_named(out, c("F", "F_df", "F_df_residual", "p_F"))
  expect_identical(out$F, NA_real_)
  expect_true(all(is.na(out)))
})

test_that("compare_performance keeps F tests separate from fit rankings", {
  model1 <- lm(mpg ~ wt, data = mtcars)
  model2 <- lm(mpg ~ wt + cyl, data = mtcars)
  baseline <- compare_performance(model1, model2, metrics = "RMSE", rank = TRUE)
  with_f <- compare_performance(model1, model2, metrics = c("RMSE", "F"), rank = TRUE)

  expect_identical(with_f$Performance_Score, baseline$Performance_Score)
  expect_identical(with_f$Name, baseline$Name)
  expect_identical(
    with_f$F,
    c(summary(model2)$fstatistic[["value"]], summary(model1)$fstatistic[["value"]])
  )
})

test_that("compare_performance keeps input order when only F tests are requested", {
  model1 <- lm(mpg ~ wt, data = mtcars)
  model2 <- lm(mpg ~ wt + cyl, data = mtcars)

  expect_identical(
    compare_performance(model1, model2, metrics = "F", rank = TRUE),
    compare_performance(model1, model2, metrics = "F")
  )
})

test_that("model_performance.glm", {
  model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
  expect_equal(model_performance(model)$R2_Tjur, 0.478, tolerance = 0.01)
  expect_named(
    model_performance(model),
    c(
      "AIC",
      "AICc",
      "BIC",
      "R2_Tjur",
      "RMSE",
      "Sigma",
      "Log_loss",
      "Score_log",
      "Score_spherical",
      "PCP"
    )
  )
})

test_that("model_performance.glm-factor", {
  model <- glm(
    factor(vs, labels = c("automatic", "manual")) ~ wt + mpg,
    data = mtcars,
    family = "binomial"
  )
  expect_equal(model_performance(model)$R2_Tjur, 0.478, tolerance = 0.01)
  expect_named(
    model_performance(model),
    c(
      "AIC",
      "AICc",
      "BIC",
      "R2_Tjur",
      "RMSE",
      "Sigma",
      "Log_loss",
      "Score_log",
      "Score_spherical",
      "PCP"
    )
  )
})

test_that("multivariate performance retains one row and reports residual covariance", {
  model <- lm(cbind(Response = mpg, disp) ~ wt, data = mtcars, weights = cyl)
  out <- model_performance(model, metrics = "SIGMA")
  residuals <- stats::residuals(model) * sqrt(stats::weights(model))
  expected <- crossprod(residuals) / stats::df.residual(model)

  expect_equal(nrow(out), 1)
  expect_type(out$Sigma, "double")
  expect_equal(attr(out, "sigma_covariance"), expected)
  expect_output(print(out), "Residual covariance")
  expect_null(attr(model_performance(model, metrics = "RMSE"), "sigma_covariance"))
})

test_that("residual covariance supports an unnamed response with default metrics", {
  response <- unname(as.matrix(mtcars[c("mpg", "disp")]))
  model <- lm(response ~ wt, data = mtcars)
  out <- model_performance(model)

  expect_equal(nrow(out), 1)
  expect_equal(
    attr(out, "sigma_covariance"),
    crossprod(stats::residuals(model)) / stats::df.residual(model)
  )

  saturated <- lm(response ~ factor(seq_len(nrow(response))))
  saturated_out <- suppressWarnings(model_performance(saturated, metrics = c("SIGMA", "RMSE")))
  expect_null(attr(saturated_out, "sigma_covariance"))
})
