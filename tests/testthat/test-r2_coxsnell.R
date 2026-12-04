test_that("r2_coxsnell", {
  model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
  expect_equal(
    r2_coxsnell(model),
    c(`Cox & Snell's R2` = 0.440140715155838),
    tolerance = 1e-3
  )
})

test_that("r2_coxsnell.glm uses log-likelihood for dispersion families", {
  m_gauss <- glm(mpg ~ wt, data = mtcars, family = gaussian())
  m_gauss_scaled <- glm(I(mpg / 100) ~ wt, data = mtcars, family = gaussian())
  ols_r2 <- summary(lm(mpg ~ wt, data = mtcars))$r.squared
  expect_equal(as.numeric(r2_coxsnell(m_gauss)), ols_r2, tolerance = 1e-6)
  expect_equal(as.numeric(r2_coxsnell(m_gauss_scaled)), ols_r2, tolerance = 1e-6)

  m_gamma <- glm(mpg ~ wt, data = mtcars, family = Gamma())
  m_gamma0 <- glm(mpg ~ 1, data = mtcars, family = Gamma())
  expected_gamma <- 1 -
    exp(-2 * (as.numeric(logLik(m_gamma)) - as.numeric(logLik(m_gamma0))) / nrow(mtcars))
  expect_equal(as.numeric(r2_coxsnell(m_gamma)), expected_gamma, tolerance = 1e-6)

  m_ig <- glm(mpg ~ wt, data = mtcars, family = inverse.gaussian())
  m_ig0 <- glm(mpg ~ 1, data = mtcars, family = inverse.gaussian())
  expected_ig <- 1 -
    exp(-2 * (as.numeric(logLik(m_ig)) - as.numeric(logLik(m_ig0))) / nrow(mtcars))
  expect_equal(as.numeric(r2_coxsnell(m_ig)), expected_ig, tolerance = 1e-6)
})

test_that("r2_coxsnell.glmmTMB uses log-likelihood for dispersion families", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(mpg ~ wt, data = mtcars, family = gaussian())
  ols_r2 <- summary(lm(mpg ~ wt, data = mtcars))$r.squared
  expect_equal(as.numeric(r2_coxsnell(m)), ols_r2, tolerance = 1e-4)
})

test_that("r2_coxsnell preserves all offsets in null model", {
  d <- data.frame(
    counts = c(18, 17, 15, 20, 10, 20, 25, 13, 12),
    outcome = gl(3, 1, 9),
    treatment = gl(3, 3),
    a = c(0.1, 0.2, -0.1, 0.3, 0.0, 0.2, 0.4, -0.2, 0.1),
    b = c(0.5, -0.3, 0.2, 0.6, -0.4, 0.3, 0.7, -0.5, 0.1)
  )
  m_multi <- glm(
    counts ~ outcome + treatment + offset(a) + offset(b),
    data = d,
    family = poisson()
  )
  m_arg <- glm(
    counts ~ outcome + treatment + offset(a),
    data = d,
    offset = b,
    family = poisson()
  )
  m_comb <- glm(
    counts ~ outcome + treatment + offset(a + b),
    data = d,
    family = poisson()
  )
  m_null <- glm(counts ~ 1 + offset(a) + offset(b), data = d, family = poisson())
  expected <- 1 -
    exp(-2 * (as.numeric(logLik(m_multi)) - as.numeric(logLik(m_null))) / nrow(d))

  expect_equal(as.numeric(r2_coxsnell(m_multi)), expected, tolerance = 1e-6)
  expect_equal(as.numeric(r2_coxsnell(m_arg)), expected, tolerance = 1e-6)
  expect_equal(as.numeric(r2_coxsnell(m_comb)), expected, tolerance = 1e-6)

  skip_if_not_installed("glmmTMB")
  m_tmb <- glmmTMB::glmmTMB(
    counts ~ outcome + treatment + offset(a) + offset(b),
    data = d,
    family = poisson()
  )
  expect_equal(as.numeric(r2_coxsnell(m_tmb)), expected, tolerance = 1e-5)
})

test_that("r2_coxsnell.glmmTMB rejects REML fits", {
  skip_if_not_installed("glmmTMB")
  m_reml <- glmmTMB::glmmTMB(mpg ~ wt, data = mtcars, family = gaussian(), REML = TRUE)
  expect_warning(
    expect_null(r2_coxsnell(m_reml)),
    regexp = "REML"
  )
  expect_null(r2_coxsnell(m_reml, verbose = FALSE))
})
