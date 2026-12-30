skip_if_not_installed("DHARMa")
skip_if_not_installed("see", minimum_version = "0.9.1")

# The homogeneity data holds `x` (fitted values) and `y` (sqrt of the absolute
# residuals). For a correctly specified model, simulated quantile residuals on
# the normal scale are standard normal and independent of the fitted values.
# Then E[sqrt(|Z|)] = 0.822 for all fitted values, and the t-statistic of the
# slope of `y` on `x` follows approximately a t-distribution with n - 2 degrees
# of freedom. With n = 4000 and fixed seeds, |t| < 3.5 is a conservative bound
# for the simulated path.
homogeneity_data <- function(model, residual_type) {
  out <- suppressMessages(check_model(
    model,
    check = "homogeneity",
    residual_type = residual_type,
    verbose = FALSE
  ))
  out$HOMOGENEITY
}

slope_t <- function(d) {
  summary(lm(y ~ x, data = d))$coefficients["x", "t value"]
}

n <- 4000

test_that("simulated homogeneity data is flat for few-trial binomial models", {
  set.seed(101)
  x <- runif(n, -2, 2)
  successes <- rbinom(n, 3, plogis(1.5 * x))
  d <- data.frame(x, successes, failures = 3 - successes)
  m <- glm(cbind(successes, failures) ~ x, data = d, family = binomial)

  sim <- homogeneity_data(m, "simulated")
  expect_named(sim, c("x", "y"))
  expect_shape(sim, nrow = n)
  expect_lt(abs(slope_t(sim)), 3.5)
  expect_equal(mean(sim$y), 0.822, tolerance = 0.03)
})

test_that("simulated homogeneity data is flat for small-count Poisson models", {
  set.seed(102)
  x <- runif(n, -1.5, 1.5)
  d <- data.frame(x, y = rpois(n, exp(-0.5 + 0.6 * x)))
  m <- glm(y ~ x, data = d, family = poisson)

  sim <- homogeneity_data(m, "simulated")
  expect_lt(abs(slope_t(sim)), 3.5)
  expect_equal(mean(sim$y), 0.822, tolerance = 0.03)

  # Pearson residuals show a trend for the same correct model
  pearson <- homogeneity_data(m, "normal")
  expect_lt(slope_t(pearson), -3.5)
})

test_that("simulated homogeneity data is flat for negative binomial models", {
  skip_if_not_installed("MASS")
  set.seed(103)
  x <- runif(n, -1.5, 1.5)
  d <- data.frame(x, y = MASS::rnegbin(n, exp(0.3 + 0.5 * x), theta = 3))
  m <- MASS::glm.nb(y ~ x, data = d)

  sim <- homogeneity_data(m, "simulated")
  expect_lt(abs(slope_t(sim)), 3.5)
  expect_equal(mean(sim$y), 0.822, tolerance = 0.03)
})

test_that("simulated homogeneity data is flat for glmmTMB negative binomial", {
  skip_if_not_installed("glmmTMB")
  set.seed(104)
  x <- runif(n, -1.5, 1.5)
  d <- data.frame(x, y = MASS::rnegbin(n, exp(0.3 + 0.5 * x), theta = 3))
  m <- glmmTMB::glmmTMB(y ~ x, data = d, family = glmmTMB::nbinom2())

  sim <- homogeneity_data(m, "simulated")
  expect_lt(abs(slope_t(sim)), 3.5)
})

test_that("the simulated residuals of the Q-Q panel are reused", {
  set.seed(105)
  d <- data.frame(x = rnorm(200))
  d$y <- rpois(200, exp(0.3 + 0.5 * d$x))
  m <- glm(y ~ x, data = d, family = poisson)

  calls <- 0
  orig <- simulate_residuals
  testthat::local_mocked_bindings(
    simulate_residuals = function(...) {
      calls <<- calls + 1
      orig(...)
    }
  )
  checks <- suppressMessages(check_model(
    m,
    check = c("qq", "homogeneity"),
    verbose = FALSE
  ))
  expect_identical(calls, 1)
  expect_named(checks, c("QQ", "HOMOGENEITY"), ignore.order = TRUE)
})

test_that("Pearson-based homogeneity data is kept for Gaussian models", {
  m <- lm(mpg ~ wt, data = mtcars)
  expected <- data.frame(
    x = stats::fitted(m),
    y = sqrt(abs(stats::rstandard(m)))
  )
  out <- homogeneity_data(m, "normal")
  expect_equal(out, expected, ignore_attr = TRUE)
  expect_equal(homogeneity_data(m, NULL), expected, ignore_attr = TRUE)
})

test_that("the Bernoulli homogeneity panel stays omitted", {
  m <- glm(am ~ wt, data = mtcars, family = binomial)
  checks <- suppressMessages(check_model(m, verbose = FALSE))
  expect_false("HOMOGENEITY" %in% names(checks))
})

test_that("homogeneity with simulated residuals works with na.action = na.exclude", {
  skip_if_not_installed("DHARMa", minimum_version = "0.6.0")

  d <- mtcars
  d$cyl[c(1, 5)] <- NA
  d$count <- round(d$mpg)

  m_exclude <- glm(
    count ~ cyl + wt,
    data = d,
    family = poisson(),
    na.action = stats::na.exclude
  )

  set.seed(123)
  simres <- simulate_residuals(m_exclude)

  out <- .model_diagnostic_homogeneity_simres(m_exclude, simres)

  # Ohne Fix wird hier NULL zurückgegeben, da stats::fitted(m_exclude) NAs enthält
  expect_s3_class(out, "data.frame")
  expect_identical(nrow(out), as.integer(stats::nobs(m_exclude)))
  expect_false(anyNA(out$x))
  expect_false(anyNA(out$y))

  expected_z <- stats::residuals(
    simres,
    quantile_function = stats::qnorm,
    outlier_values = c(-7, 7)
  )
  expected_fitted <- stats::na.omit(as.numeric(stats::fitted(m_exclude)))

  expect_equal(out$x, as.numeric(expected_fitted))
  expect_equal(out$y, sqrt(abs(as.numeric(expected_z))))

  # Sicherstellen, dass .check_model_homogeneity_glm() nicht auf
  # Pearson-Residuen zurückfällt
  out_glm <- .check_model_homogeneity_glm(
    m_exclude,
    residual_type = "simulated",
    qq = simres
  )
  expect_equal(out_glm, out)
})


test_that("check_homogeneity.afex_aov errors if all between variables are covariates", {
  skip_if_not_installed("afex")
  skip_if_not_installed("car")

  set.seed(123)
  d <- data.frame(
    id = factor(rep(1:10, each = 2)),
    w = factor(rep(c("a", "b"), times = 10)),
    cov = rep(rnorm(10), each = 2),
    y = rnorm(20)
  )

  m <- suppressWarnings(afex::aov_ez(
    id = "id",
    dv = "y",
    data = d,
    within = "w",
    between = "cov",
    factorize = FALSE
  ))

  expect_error(
    check_homogeneity(m),
    regex = "Levene's test is not appropriate",
    fixed = TRUE
  )
})


test_that("print.check_homogeneity returns input invisibly when value is NA", {
  x <- NA_real_
  attr(x, "method") <- "Bartlett Test"
  class(x) <- c("check_homogeneity", "see_check_homogeneity", class(x))

  expect_warning(
    res <- withVisible(print(x)),
    "Could not perform Bartlett Test"
  )
  expect_false(res$visible)
  expect_identical(res$value, x)
})
