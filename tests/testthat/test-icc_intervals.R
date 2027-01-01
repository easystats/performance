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

  # without fixed intercept
  m <- suppressWarnings(rstanarm::stan_glmer(
    Reaction ~ 0 + Days + (1 | Subject),
    data = sleepstudy,
    family = gaussian(),
    chains = 1,
    iter = 200,
    seed = 123,
    refresh = 0
  ))
  samples <- .posterior_variances(m, NULL, NULL, "lognormal", verbose = FALSE)
  expect_equal(
    samples$random,
    as.matrix(m)[, "Sigma[Subject:(Intercept),(Intercept)]"],
    tolerance = 1e-6,
    ignore_attr = TRUE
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

test_that("icc, residual variance for the families in rstanarm, #1142", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("mgcv")
  set.seed(123)
  d <- data.frame(g = gl(8, 12))
  eta <- 0.5 + stats::rnorm(8, sd = 0.5)[d$g]
  d$binary <- stats::rbinom(96, 1, stats::plogis(eta))
  d$count <- stats::rnbinom(96, size = 3, mu = exp(eta))
  d$positive <- stats::rgamma(96, shape = 4, scale = exp(eta) / 4)
  d$proportion <- stats::rbeta(96, 10 * stats::plogis(eta), 10 * stats::plogis(-eta))
  # models without predictors are their own null model
  fit <- function(formula, family) {
    suppressWarnings(rstanarm::stan_glmer(
      formula,
      data = d,
      family = family,
      chains = 1,
      iter = 200,
      seed = 123,
      refresh = 0
    ))
  }
  residual <- function(m, approximation = "lognormal") {
    .posterior_variances(m, NULL, m, approximation, verbose = FALSE)$residual
  }
  random <- "Sigma[g:(Intercept),(Intercept)]"

  m <- fit(binary ~ 1 + (1 | g), stats::binomial())
  variances <- as.matrix(m)[, random]
  expect_equal(
    icc(m, ci = 0.95)$ICC_adjusted[2:3],
    interval(variances / (variances + pi^2 / 3)),
    tolerance = 1e-6
  )

  m <- fit(count ~ 1 + (1 | g), rstanarm::neg_binomial_2())
  draws <- as.matrix(m)
  mu <- exp(draws[, "(Intercept)"] + draws[, random] / 2)
  cv2 <- unname(1 / mu + 1 / draws[, "reciprocal_dispersion"])
  expect_equal(residual(m), log1p(cv2), tolerance = 1e-6)
  expect_equal(residual(m, "trigamma"), trigamma(1 / cv2), tolerance = 1e-6)

  m <- fit(positive ~ 1 + (1 | g), stats::Gamma("log"))
  expect_equal(residual(m), log1p(1 / unname(as.matrix(m)[, "shape"])), tolerance = 1e-6)

  m <- fit(proportion ~ 1 + (1 | g), mgcv::betar())
  draws <- as.matrix(m)
  mu <- unname(stats::plogis(draws[, "(Intercept)"]))
  phi <- unname(draws[, "(phi)"])
  expect_equal(residual(m), 1 / (mu * (1 - mu) * (1 + phi)), tolerance = 1e-6)
  expect_equal(
    residual(m, "trigamma"),
    trigamma(mu * phi) + trigamma((1 - mu) * phi),
    tolerance = 1e-6
  )
})

test_that("icc, residual variance for the families in brms, #1142", {
  skip_if_not_installed("brms")
  draws <- list(sigma = c(1, 2), nu = c(4, 1.5), shape = c(2, 4))
  mu <- c(2, 5)
  local_mocked_bindings(
    .posterior_draws = function(model, parameter) draws[[parameter]],
    .posterior_null_mean = function(null_model) mu
  )
  d <- data.frame(y = rep(1:4, 6), g = gl(6, 4))
  residual <- function(family) {
    # the model is not compiled
    m <- brms::brm(y ~ 1 + (1 | g), data = d, family = family, empty = TRUE)
    .posterior_variance_distribution(m, NULL, m, "lognormal")
  }
  expect_equal(residual(brms::student()), c(2, Inf), tolerance = 1e-6)
  expect_equal(residual(brms::skew_normal()), c(1, 4), tolerance = 1e-6)
  expect_equal(residual(brms::lognormal()), c(1, 4), tolerance = 1e-6)
  expect_equal(residual(stats::Gamma("log")), log1p(1 / c(2, 4)), tolerance = 1e-6)
  expect_equal(residual(brms::geometric()), log1p(1 / mu + 1), tolerance = 1e-6)
  expect_equal(
    residual(brms::negbinomial()),
    log1p(1 / mu + 1 / c(2, 4)),
    tolerance = 1e-6
  )
  # not supported
  expect_null(residual(brms::weibull()))
  expect_null(residual(brms::hurdle_lognormal()))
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

  # no analytical interval for models without predictors
  m <- glmmTMB::glmmTMB(mpg ~ 1 + (1 | cyl), data = mtcars, family = Gamma("log"))
  expect_warning(
    {
      out <- r2_nakagawa(m, ci = 0.95, ci_method = "analytical")
    },
    regex = "Could not compute confidence intervals"
  )
  expect_identical(unname(out$R2_marginal[2:3]), c(NA_real_, NA_real_))
  expect_identical(unname(out$R2_conditional[2:3]), c(NA_real_, NA_real_))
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
