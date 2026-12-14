skip_on_cran()
skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
skip_if_not_installed("lme4")

test_that("overdispersion plot data agree with the test for mixed models (#464)", {
  set.seed(101)
  d <- data.frame(
    x = runif(1000),
    f = factor(sample(1:200, size = 1000, replace = TRUE))
  )
  group_intercepts <- rnorm(nlevels(d$f))
  d$y <- rpois(nrow(d), exp(2 * d$x + group_intercepts[d$f]))
  m <- suppressMessages(lme4::glmer(y ~ x + (1 | f), data = d, family = poisson))

  test_ratio <- check_overdispersion(m)$dispersion_ratio
  expect_true(is.finite(test_ratio))

  pd <- .model_diagnostic_overdispersion(m)
  plot_ratio <- sum(pd$Res2) / sum(pd$V)
  # The plot ratio is the aggregate of the pointwise comparison and the test
  # ratio compares residual variances around the mean residual. The 10% tolerance
  # allows for this difference between the two simulation-based summaries. With
  # a family-variance reference the plot ratio is much larger.
  expect_equal(plot_ratio, test_ratio, tolerance = 0.1)
  expect_lt(plot_ratio, 1.5)
})

test_that("overdispersion plot data are unchanged for non-simulated models", {
  set.seed(1)
  d <- data.frame(x = rnorm(200))
  d$y <- rpois(200, exp(0.5 + 0.3 * d$x))
  m <- glm(y ~ x, data = d, family = poisson)
  pd <- .model_diagnostic_overdispersion(m)
  mu <- unname(stats::fitted(m))
  expect_equal(unname(pd$Predicted), mu)
  expect_equal(unname(pd$V), mu)
  expect_equal(unname(pd$Res2), (d$y - mu)^2)
})
