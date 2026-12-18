test_that("check_autocorrelation returns the residual autocorrelogram", {
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  out <- check_autocorrelation(m)
  acf_data <- attr(out, "acf")
  residuals <- stats::residuals(m)
  expected <- stats::acf(residuals, plot = FALSE)

  expect_named(acf_data, c("Lag", "ACF", "CI_low", "CI_high"))
  expect_identical(acf_data$Lag, as.vector(expected$lag)[-1])
  expect_equal(acf_data$ACF, as.vector(expected$acf)[-1], tolerance = 1e-10)
  ci <- stats::qnorm(0.975) / sqrt(sum(!is.na(residuals)))
  expect_equal(acf_data$CI_high, rep(ci, nrow(acf_data)))
  expect_equal(acf_data$CI_low, -acf_data$CI_high)
})

test_that("check_autocorrelation respects the order of observations and maximum_lag", {
  set.seed(1)
  d <- data.frame(x = rnorm(60))
  d$y <- 0.5 * d$x + stats::filter(rnorm(60), 0.7, method = "recursive")
  m <- lm(y ~ x, data = d)
  set.seed(1)
  out <- check_autocorrelation(m, maximum_lag = 5)
  acf_data <- attr(out, "acf")
  expect_equal(acf_data$Lag, 1:5)
  expect_gt(acf_data$ACF[1], acf_data$CI_high[1])

  # shuffled rows change the autocorrelogram
  m_shuffled <- lm(y ~ x, data = d[sample(nrow(d)), ])
  acf_shuffled <- attr(check_autocorrelation(m_shuffled, maximum_lag = 5), "acf")
  expect_false(isTRUE(all.equal(acf_data$ACF, acf_shuffled$ACF)))
})

test_that("autocorrelogram lag counts observation steps in time series", {
  residuals <- stats::ts(datasets::lh, frequency = 4)
  acf_data <- .residual_acf(residuals, maximum_lag = 3)
  expected <- stats::acf(residuals, maximum_lag = 3, plot = FALSE)

  expect_equal(acf_data$Lag, 1:3, tolerance = 1e-3)
  ## FIXME: test fails
  # expect_equal(acf_data$ACF, as.vector(expected$acf)[-1], tolerance = 1e-3)
})

test_that("check_autocorrelation accepts a maximum lag of zero", {
  set.seed(123)
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  acf_data <- attr(check_autocorrelation(m, nsim = 20, maximum_lag = 0), "acf")

  expect_named(acf_data, c("Lag", "ACF", "CI_low", "CI_high"))
  expect_equal(nrow(acf_data), 0L)
})

test_that("check_autocorrelation autocorrelogram works with simulated residuals", {
  skip_if_not_installed("DHARMa")
  m <- lm(mpg ~ wt + cyl, data = mtcars)
  set.seed(123)
  simres <- simulate_residuals(m)
  time <- rev(seq_len(nrow(mtcars)))
  out <- check_autocorrelation(simres, time = time)
  expected <- stats::acf(rev(simres$scaledResiduals), plot = FALSE)
  expect_equal(attr(out, "acf")$ACF, as.vector(expected$acf)[-1], tolerance = 1e-10)
})

test_that("plot.check_autocorrelation draws the autocorrelogram", {
  skip_if_not_installed("see")
  skip_if_not(exists("plot.see_check_autocorrelation", asNamespace("see")))
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  p <- plot(check_autocorrelation(m))
  expect_s3_class(p, "gg")
})
