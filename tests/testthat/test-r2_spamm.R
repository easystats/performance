skip_if_not_installed("spaMM")
skip_if_not_installed("lme4")

test_that("r2() for spaMM Gaussian mixed models matches Nakagawa's R2", {
  m <- spaMM::fitme(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy, method = "REML")
  ref <- r2_nakagawa(lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy))
  out <- r2(m)
  expect_s3_class(out, "r2_nakagawa")
  expect_equal(out$R2_conditional, ref$R2_conditional, tolerance = 1e-2, ignore_attr = TRUE)
  expect_equal(out$R2_marginal, ref$R2_marginal, tolerance = 1e-2, ignore_attr = TRUE)
  expect_true("R2_conditional" %in% colnames(suppressWarnings(model_performance(m))))
})

test_that("r2() for spaMM models with spatial random effects", {
  set.seed(1)
  d <- lme4::sleepstudy
  d$x <- stats::runif(nrow(d))
  d$y <- stats::runif(nrow(d))
  m <- spaMM::fitme(Reaction ~ Days + Matern(1 | x + y) + (1 | Subject), data = d)
  out <- r2(m)
  expect_s3_class(out, "r2_nakagawa")
  expect_gt(out$R2_conditional, out$R2_marginal)
})

test_that("r2() for spaMM models without random effects", {
  m <- spaMM::fitme(Reaction ~ Days, data = lme4::sleepstudy)
  out <- r2(m)
  expect_equal(out$R2, summary(lm(Reaction ~ Days, data = lme4::sleepstudy))$r.squared, ignore_attr = TRUE)
  expect_named(out, c("R2", "R2_adjusted"))
})

test_that("r2() for spaMM GLMMs returns the spaMM pseudo-R2", {
  m <- spaMM::fitme(
    count ~ spray + (1 | rep),
    data = transform(InsectSprays, rep = rep(1:6, 12)),
    family = poisson()
  )
  out <- r2(m)
  expect_equal(
    out$R2,
    suppressWarnings(spaMM::pseudoR2(m, verbose = FALSE)),
    ignore_attr = TRUE
  )
})

test_that("r2() for spaMM models with random slopes is not supported", {
  m <- spaMM::fitme(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  expect_message(r2(m), "random slopes")
  out <- suppressMessages(r2(m))
  expect_null(out)
})

test_that("r2() for spaMM models with a residual dispersion model", {
  d <- lme4::sleepstudy
  d$x <- d$Days
  m <- spaMM::fitme(Reaction ~ x + (1 | Subject), data = d, resid.model = ~x)
  out <- r2(m)
  # residual variance: mean of exp() of the linear predictor of the dispersion
  phi <- exp(cbind(1, d$x) %*% m$phi.object$fittedPars)
  X <- cbind(1, d$x)
  var_fixed <- stats::var(as.vector(X %*% spaMM::fixef(m)))
  var_random <- spaMM::VarCorr(m)$Variance[1]
  expect_equal(
    out$R2_marginal,
    var_fixed / (var_fixed + var_random + mean(phi)),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})

test_that("model_performance() for spaMM models returns one row", {
  m <- spaMM::fitme(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  ref <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy, REML = FALSE)
  out <- suppressWarnings(model_performance(m))
  expect_identical(nrow(out), 1L)
  expect_equal(out$AIC, stats::AIC(ref), tolerance = 1e-4)
})
