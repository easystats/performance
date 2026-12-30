skip_on_os("mac")
skip_on_cran()
skip_if_not_installed("lme4")

# equal-tailed interval, as in `bayestestR::eti()`
interval <- function(x) unname(stats::quantile(x, c(0.025, 0.975)))


# Bayesian models ------------

test_that("icc and r2_nakagawa, credible intervals of linear mixed models, #1142", {
  skip_if_not_installed("rstanarm")
  data(sleepstudy, package = "lme4")
  m <- suppressWarnings(rstanarm::stan_glmer(
    Reaction ~ Days + (Days | Subject),
    data = sleepstudy,
    family = gaussian(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  ))

  # variance components of each draw
  draws <- as.matrix(m)
  x <- sleepstudy$Days
  random <- draws[, "Sigma[Subject:(Intercept),(Intercept)]"] +
    2 * mean(x) * draws[, "Sigma[Subject:Days,(Intercept)]"] +
    mean(x^2) * draws[, "Sigma[Subject:Days,Days]"]
  fixed <- draws[, "Days"]^2 * stats::var(x)
  residual <- draws[, "sigma"]^2
  total <- fixed + random + residual

  out <- icc(m, ci = 0.95)
  expect_identical(attributes(out)$ci, 0.95)
  expect_equal(
    out$ICC_adjusted[2:3],
    interval(random / (random + residual)),
    tolerance = 1e-3
  )
  expect_equal(out$ICC_unadjusted[2:3], interval(random / total), tolerance = 1e-3)
  expect_equal(out[1, ], icc(m), tolerance = 1e-6, ignore_attr = TRUE)

  out <- r2_nakagawa(m, ci = 0.95)
  expect_equal(unname(out$R2_marginal[2:3]), interval(fixed / total), tolerance = 1e-3)
  expect_equal(
    unname(out$R2_conditional[2:3]),
    interval((fixed + random) / total),
    tolerance = 1e-3
  )
})

test_that("icc, credible intervals of count models, #1142", {
  skip_if_not_installed("rstanarm")
  data(cbpp, package = "lme4")
  # a model without predictors is its own null model
  m <- suppressWarnings(rstanarm::stan_glmer(
    incidence ~ 1 + offset(log(size)) + (1 | herd),
    data = cbpp,
    family = poisson(),
    chains = 1,
    iter = 500,
    seed = 123,
    refresh = 0
  ))
  draws <- as.matrix(m)
  random <- draws[, "Sigma[herd:(Intercept),(Intercept)]"]
  mu <- exp(draws[, "(Intercept)"] + random / 2) * mean(cbpp$size)

  samples <- .posterior_variances(m, NULL, m, "lognormal", verbose = FALSE)
  expect_equal(samples$random, random, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(samples$residual, log1p(1 / mu), tolerance = 1e-6, ignore_attr = TRUE)
  samples <- .posterior_variances(m, NULL, m, "delta", verbose = FALSE)
  expect_equal(samples$residual, 1 / mu, tolerance = 1e-6, ignore_attr = TRUE)
  expect_true(all(samples$fixed == 0))

  out <- icc(m, ci = 0.9)
  expect_gt(out$ICC_adjusted[1], out$ICC_adjusted[2])
  expect_lt(out$ICC_adjusted[1], out$ICC_adjusted[3])
})

test_that("icc, credible intervals of brms models, #1142", {
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  m <- insight::download_model("brms_mixed_1")
  skip_if(is.null(m))
  out <- icc(m, ci = 0.95)
  expect_identical(nrow(out), 3L)
  expect_equal(out[1, ], icc(m), tolerance = 1e-6, ignore_attr = TRUE)
  for (i in c("ICC_adjusted", "ICC_unadjusted")) {
    expect_gt(out[[i]][1], out[[i]][2])
    expect_lt(out[[i]][1], out[[i]][3])
  }
})


# bootstrap intervals ------------

test_that("icc and r2_nakagawa, intervals use the approximation of the estimate", {
  data(sleepstudy, package = "lme4")
  sleepstudy$slow <- as.integer(sleepstudy$Reaction > 290)
  m <- lme4::glmer(slow ~ 1 + (1 | Subject), data = sleepstudy, family = binomial())
  samples <- function(...) {
    set.seed(123)
    .sample_variances(m, iterations = 5, tolerance = 1e-5, ...)$residual
  }
  expect_equal(samples(), rep(pi^2 / 3, 5), tolerance = 1e-6)
  # 1 / (p * (1 - p))
  expect_true(all(samples(approximation = "observation_level") >= 4))

  set.seed(123)
  out1 <- icc(m, ci = 0.95, iterations = 10)
  set.seed(123)
  out2 <- icc(m, ci = 0.95, iterations = 10, approximation = "observation_level")
  # larger residual variance for the estimate and for the interval
  expect_true(all(out2$ICC_adjusted < out1$ICC_adjusted))
  set.seed(123)
  out1 <- r2_nakagawa(m, ci = 0.95, iterations = 10)
  set.seed(123)
  out2 <- r2_nakagawa(m, ci = 0.95, iterations = 10, approximation = "observation_level")
  expect_true(all(out2$R2_conditional < out1$R2_conditional))
})

test_that("icc, bootstrap refits the null model to the simulated response", {
  data(cbpp, package = "lme4")
  m <- lme4::glmer(incidence ~ size + (1 | herd), data = cbpp, family = poisson())
  set.seed(123)
  out <- .sample_variances(m, iterations = 5, tolerance = 1e-5)
  expect_gt(stats::sd(out$residual), 0.001)
})

test_that("icc, intervals are missing if they are not available", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(mpg ~ wt + (1 | cyl), data = mtcars, family = Gamma("log"))
  expect_warning(
    {
      out <- icc(m, ci = 0.95, ci_method = "analytical")
    },
    regex = "Could not compute confidence intervals"
  )
  expect_identical(out$ICC_unadjusted[2:3], c(NA_real_, NA_real_))
  expect_equal(out$ICC_adjusted[1], icc(m)$ICC_adjusted, tolerance = 1e-6)
})

test_that("intervals for models from nlme", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  skip_if_not_installed("boot")
  data(sleepstudy, package = "lme4")
  m <- nlme::lme(Reaction ~ Days, data = sleepstudy, random = ~ 1 | Subject)
  set.seed(123)
  out <- as.data.frame(icc(m, ci = 0.95, iterations = 20))
  expect_identical(nrow(out), 3L)
  expect_lt(out$ICC_adjusted[2], out$ICC_adjusted[1])
  expect_gt(out$ICC_adjusted[3], out$ICC_adjusted[1])
})
