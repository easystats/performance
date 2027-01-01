test_that("check_autocorrelation", {
  data(mtcars)
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  set.seed(123)
  out <- check_autocorrelation(m)
  expect_equal(as.vector(out), 0.316, ignore_attr = TRUE, tolerance = 1e-2)
  expect_identical(
    capture.output(print(out)),
    "OK: Residuals appear to be independent and not autocorrelated (p = 0.316)."
  )
})

test_that("check_autocorrelation, blocks of simulated responses", {
  data(mtcars)
  m <- lm(mpg ~ wt + cyl, data = mtcars)
  res <- residuals(m)
  x <- insight::get_modelmatrix(m)
  durbin_watson <- function(e) sum(diff(e)^2) / sum(e^2)
  # `nsim` is no multiple of the block size
  set.seed(123)
  simulated <- replicate(130, {
    y <- fitted(m) + sample(res, replace = TRUE)
    durbin_watson(lm.fit(x, y)$residuals)
  })
  p <- mean(durbin_watson(res) < simulated)
  set.seed(123)
  out <- check_autocorrelation(m, nsim = 130)
  expect_equal(as.vector(out), 2 * min(p, 1 - p), tolerance = 1e-8)
})
