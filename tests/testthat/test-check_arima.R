test_that("check_* functions support Arima models", {
  m <- stats::arima(
    datasets::AirPassengers,
    order = c(2, 1, 1),
    seasonal = c(0, 1, 0)
  )

  out <- check_normality(m)
  expect_s3_class(out, "check_normality")
  expect_gte(as.vector(out), 0)
  expect_lte(as.vector(out), 1)

  # `stats::arima()` models have no fitted values
  expect_error(check_heteroscedasticity(m), "Fitted values")

  out <- check_autocorrelation(m)
  expect_s3_class(out, "check_autocorrelation")
  expect_named(attributes(out)$statistic, "Q*")
  # lag is 2 * frequency = 24, fitdf = p + q = 3
  expect_identical(attributes(out)$df, c(df = 21))
  expect_equal(
    as.vector(out),
    stats::Box.test(stats::residuals(m), lag = 24, type = "Ljung-Box", fitdf = 3)$p.value,
    ignore_attr = TRUE
  )
  out <- check_autocorrelation(m, lag = 12)
  expect_identical(attributes(out)$df, c(df = 9))
  # residual autocorrelogram, as for the other methods
  acf_df <- attr(check_autocorrelation(m, maximum_lag = 6), "acf")
  expect_identical(acf_df$Lag, as.numeric(1:6))
  expect_named(acf_df, c("Lag", "ACF", "CI_low", "CI_high"))
})

test_that("check_model() uses standardized residuals for Arima models", {
  skip_on_cran()
  skip_if_not_installed("see")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("patchwork")
  m <- stats::arima(
    datasets::AirPassengers,
    order = c(2, 1, 1),
    seasonal = c(0, 1, 0)
  )
  out <- check_model(m, check = c("qq", "normality"))
  expect_named(out, c("QQ", "NORM"))
  expect_lt(max(abs(out$QQ$y)), 6)

  skip_if_not_installed("forecast")
  m <- forecast::Arima(
    datasets::AirPassengers,
    order = c(2, 1, 1),
    seasonal = c(0, 1, 0)
  )
  out <- check_model(m, check = c("qq", "homogeneity", "linearity", "normality"))
  expect_named(out, c("QQ", "NORM", "NCV", "HOMOGENEITY"))
  expect_lt(max(abs(out$QQ$y)), 6)
  expect_equal(
    out$HOMOGENEITY$y,
    sqrt(abs(as.numeric(stats::residuals(m)) / sqrt(m$sigma2))),
    ignore_attr = TRUE
  )
})

test_that("forecast::Arima models are supported", {
  skip_if_not_installed("forecast")
  m <- forecast::Arima(
    datasets::AirPassengers,
    order = c(2, 1, 1),
    include.mean = FALSE,
    seasonal = c(0, 1, 0)
  )
  expect_s3_class(check_normality(m), "check_normality")
  out <- check_heteroscedasticity(m)
  expect_s3_class(out, "check_heteroscedasticity")
  expect_named(attributes(out)$statistic, "BP")
  expect_s3_class(check_autocorrelation(m), "check_autocorrelation")
})
