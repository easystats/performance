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
