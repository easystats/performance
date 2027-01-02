# Models with a response that is computed in the formula must give the same
# results as models with the stored response
computed_response_models <- function() {
  d <- mtcars
  d$status <- d$am + 1
  d$automatic <- 1 - d$am
  d$log_mpg <- log(d$mpg)
  d$count <- d$carb + 1
  list(
    data = d,
    computed = list(
      binary = stats::glm(status == 2 ~ wt, data = d, family = stats::binomial()),
      reversed = stats::glm(am == 0 ~ wt, data = d, family = stats::binomial()),
      factor = stats::glm(factor(status) ~ wt, data = d, family = stats::binomial()),
      count = stats::glm(I(carb + 1) ~ wt + qsec, data = d, family = stats::poisson()),
      log = stats::lm(log(mpg) ~ wt + qsec, data = d)
    ),
    stored = list(
      binary = stats::glm(am ~ wt, data = d, family = stats::binomial()),
      reversed = stats::glm(automatic ~ wt, data = d, family = stats::binomial()),
      factor = stats::glm(am ~ wt, data = d, family = stats::binomial()),
      count = stats::glm(count ~ wt + qsec, data = d, family = stats::poisson()),
      log = stats::lm(log_mpg ~ wt + qsec, data = d)
    )
  )
}

expect_same_results <- function(models, which, fun) {
  for (i in which) {
    expect_equal(
      fun(models$computed[[i]]),
      fun(models$stored[[i]]),
      ignore_attr = TRUE,
      info = i
    )
  }
}

test_that("indices use the computed response of the model", {
  models <- computed_response_models()
  all_models <- names(models$computed)
  binary <- c("binary", "reversed", "factor")

  expect_same_results(models, all_models, function(x) {
    performance_rmse(x, normalized = TRUE)
  })
  expect_same_results(models, all_models, r2_prediction)
  expect_same_results(models, all_models, r2.default)
  expect_same_results(models, binary, r2_tjur)
  expect_same_results(models, binary, r2_efron)
  expect_same_results(models, binary, performance_logloss)
  expect_same_results(models, binary, function(x) {
    performance_pcp(x)[c("pcp_model", "pcp_m0")]
  })
  expect_same_results(models, binary, performance_score)
  expect_same_results(models, binary, function(x) as.data.frame(binned_residuals(x)))
  expect_same_results(models, "log", r2_xu)

  # known values
  m <- models$computed$reversed
  expect_equal(
    performance_pcp(m)$pcp_model,
    performance_pcp(models$stored$binary)$pcp_model,
    tolerance = 1e-6
  )
  m <- models$computed$log
  expect_equal(unname(r2_prediction(m)$R2), summary(m)$r.squared, tolerance = 1e-6)
})

test_that("performance_mae() uses the computed response of the model", {
  models <- computed_response_models()
  expect_same_results(models, c("binary", "reversed", "count", "log"), performance_mae)
  # the mean absolute error is the mean absolute residual
  m1 <- models$computed$log
  m2 <- stats::lm(scale(mpg) ~ wt, data = mtcars)
  expect_equal(performance_mae(m1), mean(abs(stats::residuals(m1))), tolerance = 1e-6)
  expect_equal(performance_mae(m2), mean(abs(stats::residuals(m2))), tolerance = 1e-6)
  # missing residuals are ignored, as in performance_rmse()
  m3 <- stats::lm(Ozone ~ Wind, data = airquality)
  m4 <- stats::lm(Ozone ~ Wind, data = airquality, na.action = stats::na.exclude)
  expect_equal(performance_mae(m4), performance_mae(m3), tolerance = 1e-6)
  expect_equal(performance_rmse(m4), performance_rmse(m3), tolerance = 1e-6)
})

test_that(".model_response() computes the response for new data", {
  new_data <- mtcars[1:5, ]
  m <- stats::lm(scale(mpg) ~ wt, data = mtcars)
  expect_equal(
    .model_response(m, new_data),
    (new_data$mpg - mean(mtcars$mpg)) / stats::sd(mtcars$mpg),
    tolerance = 1e-6
  )
  m <- stats::glm(cbind(carb, 8 - carb) ~ wt, data = mtcars, family = stats::binomial())
  expect_equal(
    .model_response(m, new_data),
    cbind(new_data$carb, 8 - new_data$carb),
    ignore_attr = TRUE
  )
})

test_that("r2() of Gaussian GLMs uses the computed response (insight, #1437)", {
  m1 <- stats::glm(I(mpg / 10) ~ wt, data = mtcars)
  m2 <- stats::lm(mpg ~ wt, data = mtcars)
  expect_equal(r2(m1)$R2, summary(m2)$r.squared, tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("models without a method for model.frame() use the computed response", {
  skip_if_not_installed("nlme")
  # unique name, because `get_data()` prefers global objects for these models
  log_cars <- transform(mtcars, log_mpg = log(mpg))
  rmse <- function(x) performance_rmse(x, normalized = TRUE)
  m1 <- nlme::gls(log(mpg) ~ wt, data = log_cars)
  m2 <- nlme::gls(log_mpg ~ wt, data = log_cars)
  expect_equal(rmse(m1), rmse(m2), tolerance = 1e-6)
  m1 <- nlme::lme(log(mpg) ~ wt, random = ~ 1 | cyl, data = log_cars)
  m2 <- nlme::lme(log_mpg ~ wt, random = ~ 1 | cyl, data = log_cars)
  expect_equal(rmse(m1), rmse(m2), tolerance = 1e-6)
})

test_that("residuals of models from estimatr use the computed response", {
  skip_if_not_installed("estimatr")
  m <- estimatr::iv_robust(log(mpg) ~ wt | hp, data = mtcars)
  expected <- log(mtcars$mpg) - m$fitted.values
  expect_equal(stats::residuals(m), expected, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(performance_rmse(m), sqrt(mean(expected^2)), tolerance = 1e-6)
})

test_that("r2_somers() uses the computed response of the model", {
  skip_if_not_installed("correlation")
  models <- computed_response_models()
  expect_same_results(models, c("binary", "reversed", "factor"), r2_somers)
  expect_gt(r2_somers(models$computed$reversed), 0)
})

test_that("cross-validation uses the computed response of the model", {
  models <- computed_response_models()
  seeded <- function(fun) {
    function(x) {
      set.seed(123)
      fun(x)
    }
  }
  expect_same_results(models, "log", function(x) performance_cv(x, method = "loo"))
  expect_same_results(
    models,
    "log",
    seeded(function(x) performance_cv(x, method = "k_fold"))
  )
  expect_same_results(
    models,
    "log",
    seeded(function(x) performance_cv(x, method = "holdout"))
  )
  expect_same_results(models, "log", function(x) {
    performance_cv(x, data = models$data[1:20, ])
  })
  expect_same_results(models, "log", seeded(performance_accuracy))
  expect_same_results(
    models,
    c("binary", "reversed", "factor"),
    seeded(function(x) suppressWarnings(performance_accuracy(x, verbose = FALSE)))
  )
  expect_same_results(
    models,
    c("binary", "reversed", "factor", "log"),
    seeded(function(x) suppressWarnings(performance_accuracy(x, method = "boot", n = 20)))
  )

  # leave-one-out errors of a linear model
  m <- models$computed$log
  expect_equal(
    performance_cv(m, method = "loo")$MSE,
    mean((residuals(m) / (1 - hatvalues(m)))^2),
    tolerance = 1e-6
  )

  # a scaled response is scaled with the mean and SD of the training data
  m <- stats::lm(scale(mpg) ~ wt, data = models$data)
  test_data <- models$data[1:10, ]
  expect_equal(
    performance_cv(m, data = test_data)$MSE,
    mean(((test_data$mpg - mean(mtcars$mpg)) / sd(mtcars$mpg) - predict(m, test_data))^2),
    tolerance = 1e-6
  )
})

test_that("check functions use the computed response of the model", {
  models <- computed_response_models()
  for (i in c("binary", "reversed", "count")) {
    set.seed(123)
    out1 <- as.data.frame(check_predictions(models$computed[[i]], iterations = 5))
    set.seed(123)
    out2 <- as.data.frame(check_predictions(models$stored[[i]], iterations = 5))
    expect_equal(as.numeric(out1$y), as.numeric(out2$y), ignore_attr = TRUE, info = i)
  }

  # log-transformed responses are still shown on the original scale
  out <- check_predictions(models$computed$log, iterations = 5)
  expect_equal(out$y, mtcars$mpg, ignore_attr = TRUE)
  expect_gt(min(out$sim_1), 5)

  # response and simulations have the same scale, also if `exp()` does not
  # return the variable
  set.seed(123)
  out <- check_predictions(stats::lm(log(mpg / 10) ~ wt, data = mtcars), iterations = 5)
  expect_equal(out$y, mtcars$mpg / 10, ignore_attr = TRUE)
  expect_lt(max(out$sim_1), 10)
})

test_that("check_predictions() uses the computed response of Bayesian models", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  fit <- function(formula) {
    suppressWarnings(rstanarm::stan_glm(
      formula,
      data = mtcars,
      refresh = 0,
      iter = 200,
      chains = 1,
      seed = 123
    ))
  }
  out <- check_predictions(fit(log(mpg) ~ wt), iterations = 5)
  expect_equal(out$y, mtcars$mpg, ignore_attr = TRUE)
  expect_gt(min(out$sim_1), 5)

  out <- check_predictions(fit(log(mpg / 10) ~ wt), iterations = 5)
  expect_equal(out$y, mtcars$mpg / 10, ignore_attr = TRUE)
  expect_lt(max(out$sim_1), 10)
})

test_that("the computed response does not need the data of the model", {
  fit <- function() {
    hidden <- mtcars
    hidden$status <- hidden$am + 1
    m <- stats::glm(status == 2 ~ wt, data = hidden, family = stats::binomial())
    environment(m$formula) <- baseenv()
    environment(attr(m$model, "terms")) <- baseenv()
    environment(m$terms) <- baseenv()
    m
  }
  m <- fit()
  ref <- stats::glm(am ~ wt, data = mtcars, family = stats::binomial())
  expect_equal(r2_tjur(m), r2_tjur(ref), tolerance = 1e-6)
  expect_equal(performance_logloss(m), performance_logloss(ref), tolerance = 1e-6)
})

test_that("r2_mlm() uses the computed responses of the model", {
  d <- transform(mtcars, log_mpg = log(mpg))
  m1 <- stats::lm(cbind(log(mpg), disp) ~ wt + hp, data = d)
  m2 <- stats::lm(cbind(log_mpg, disp) ~ wt + hp, data = d)
  expect_equal(r2_mlm(m1), r2_mlm(m2), tolerance = 1e-6)
})

test_that("mixed models with a computed response", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  d <- transform(sleepstudy, slow = as.numeric(Reaction > 300))
  m1 <- lme4::glmer(Reaction > 300 ~ Days + (1 | Subject), data = d, family = binomial())
  m2 <- lme4::glmer(slow ~ Days + (1 | Subject), data = d, family = binomial())
  expect_equal(r2_tjur(m1), r2_tjur(m2), tolerance = 1e-5)
  expect_equal(performance_logloss(m1), performance_logloss(m2), tolerance = 1e-5)
  expect_equal(
    performance_score(m1),
    performance_score(m2),
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})
