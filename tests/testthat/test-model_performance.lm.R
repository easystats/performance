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

test_that("model_performance.mlm returns one row, #430", {
  model <- lm(cbind(mpg, disp) ~ wt, data = mtcars)
  out <- model_performance(model)
  expect_length(rownames(out), 1L)
  expect_true(all(c("RMSE", "Sigma") %in% colnames(out)))
})

test_that("model_performance() accepts custom metric functions (#254)", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  out <- model_performance(
    model,
    metrics = list("R2", N = insight::n_obs, Sigma = insight::get_sigma)
  )
  expect_named(out, c("R2", "N", "Sigma"))
  expect_identical(out$N, 32L)
  expect_identical(out$R2, model_performance(model, metrics = "R2")$R2)
  out <- model_performance(model, metrics = list(N = insight::n_obs))
  expect_named(out, "N")
  out <- model_performance(model, metrics = list(CI = function(x) c(lo = 1, hi = 2)))
  expect_named(out, c("lo", "hi"))
  expect_error(model_performance(model, metrics = list(N = 1)), "named functions")
})


test_that("custom metric functions reject empty results", {
  model <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    model_performance(model, metrics = list(Empty = function(x) NULL)),
    "Custom metric `Empty` must return at least one value.",
    fixed = TRUE
  )
  expect_error(
    model_performance(model, metrics = list("R2", Empty = function(x) numeric())),
    "Custom metric `Empty` must return at least one value.",
    fixed = TRUE
  )
})

test_that("built-in and custom metric column names must be unique", {
  model <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    model_performance(model, metrics = list("R2", R2 = function(x) 1)),
    "Duplicate metric column names: `R2`.",
    fixed = TRUE
  )
  expect_error(
    model_performance(model, metrics = list("all", CI = function(x) c(R2 = 1, upper = 2))),
    "Duplicate metric column names: `R2`.",
    fixed = TRUE
  )
  expect_error(
    model_performance(model, metrics = list(CI = function(x) c(lower = 1, upper = 2), upper = function(x) 3)),
    "Duplicate metric column names: `upper`.",
    fixed = TRUE
  )
})
