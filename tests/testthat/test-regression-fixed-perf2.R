# Regression tests for issues fixed by earlier changes.

test_that("`plot(check_heteroscedasticity())` gives no loess warnings for discrete fitted values (#408)", {
  skip_if_not_installed("see", minimum_version = "0.15.0")
  set.seed(1)
  d <- data.frame(x = rpois(360, 1.7))
  d$y <- d$x + rnorm(nrow(d))
  m <- lm(y ~ x, data = d)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_warning(print(plot(check_heteroscedasticity(m))))
})

test_that("`check_model()` works for mgcv::gam() models (#405)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("see")
  m <- mgcv::gam(Sepal.Length ~ s(Petal.Length, k = 5), data = iris)
  out <- expect_no_error(suppressMessages(check_model(m)))
  expect_s3_class(out, "check_model")
  expect_true(all(c("QQ", "NCV", "OUTLIERS") %in% names(out)))
})
