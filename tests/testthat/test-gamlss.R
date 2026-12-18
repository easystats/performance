skip_if_not_installed("gamlss")
skip_if_not_installed("gamlss.dist")
skip_if_not_installed("DHARMa")

test_that("simulate_residuals() and check_residuals() work for gamlss models", {
  data("abdom", package = "gamlss.data", envir = environment())
  m <- gamlss::gamlss(
    y ~ gamlss::pb(x),
    sigma.formula = ~ gamlss::pb(x),
    family = gamlss.dist::BCT(),
    data = abdom,
    trace = FALSE
  )
  set.seed(123)
  sim <- simulate_residuals(m, iterations = 50)
  expect_s3_class(sim, "performance_simres")
  res <- residuals(sim)
  expect_length(res, nrow(abdom))
  expect_true(all(res >= 0 & res <= 1))
  set.seed(123)
  out <- check_residuals(m)
  expect_s3_class(out, "check_residuals")
  expect_gt(as.numeric(out), 0.05)
  expect_s3_class(check_model(m), "check_model")
})

test_that("simulate_residuals() works for discrete gamlss families", {
  m <- gamlss::gamlss(count ~ spray, family = gamlss.dist::PO(), data = InsectSprays, trace = FALSE)
  set.seed(123)
  out <- check_residuals(m)
  expect_s3_class(out, "check_residuals")
  expect_true(simulate_residuals(m, iterations = 20)$integerResponse)
})

test_that("simulate_residuals() uses trial counts and restores the random state", {
  dat <- data.frame(
    successes = c(0, 1, 2, 3, 2, 4, 4, 5),
    trials = c(4, 5, 6, 7, 5, 6, 7, 8),
    group = factor(rep(c("a", "b"), each = 4))
  )
  m <- gamlss::gamlss(
    cbind(successes, trials - successes) ~ group,
    family = gamlss.dist::BI(),
    data = dat,
    trace = FALSE
  )

  set.seed(12)
  before <- .Random.seed
  first <- simulate_residuals(m, iterations = 20, seed = 123)
  expect_identical(.Random.seed, before)

  set.seed(15)
  second <- simulate_residuals(m, iterations = 20, seed = 123)
  expect_identical(first$simulatedResponse, second$simulatedResponse)
  expect_identical(first$scaledResiduals, second$scaledResiduals)
  expect_identical(first$observedResponse, dat$successes)
  expect_identical(first$fittedPredictedResponse, as.numeric(fitted(m)) * dat$trials)
  expect_true(all(first$simulatedResponse <= dat$trials))
  expect_true(any(first$simulatedResponse > 1))
})

test_that("check_outliers() works for gamlss models", {
  data("abdom", package = "gamlss.data", envir = environment())
  m <- gamlss::gamlss(
    y ~ gamlss::pb(x),
    sigma.formula = ~ gamlss::pb(x),
    family = gamlss.dist::BCT(),
    data = abdom,
    trace = FALSE
  )
  res <- as.vector(insight::get_residuals(m))
  out <- check_outliers(m)
  expect_s3_class(out, "check_outliers")
  expect_length(out, nrow(abdom))
  expect_identical(which(out), which(abs(as.vector(scale(res))) > 3.291))
  out <- check_outliers(m, method = "iqr")
  expect_s3_class(out, "check_outliers")
  expect_length(out, nrow(abdom))
})
