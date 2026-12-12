skip_if_not_installed("lme4")

test_that("r2_multilevel, random intercept", {
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  m0 <- lme4::lmer(Reaction ~ 1 + (1 | Subject), data = sleepstudy)
  out <- r2_multilevel(m)
  expect_identical(
    colnames(out),
    c("Level", "R2_Snijders_Bosker", "PRV_Raudenbush_Bryk")
  )
  s2 <- stats::sigma(m)^2
  t2 <- lme4::VarCorr(m)$Subject[1]
  s0 <- stats::sigma(m0)^2
  t0 <- lme4::VarCorr(m0)$Subject[1]
  # all groups have 10 observations
  expect_equal(
    out$R2_Snijders_Bosker,
    c(1 - (s2 + t2) / (s0 + t0), 1 - (s2 / 10 + t2) / (s0 / 10 + t0)),
    tolerance = 1e-4
  )
  expect_equal(
    out$PRV_Raudenbush_Bryk,
    c(1 - s2 / s0, 1 - t2 / t0),
    tolerance = 1e-4
  )
  expect_equal(out$PRV_Raudenbush_Bryk[1], 0.50968725, tolerance = 1e-4)
  # user-supplied null model
  expect_identical(r2_multilevel(m, null_model = m0), out)
})

test_that("r2_multilevel, random slope model uses intercept-only null model", {
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
  out <- r2_multilevel(m)
  expect_equal(out$R2_Snijders_Bosker[1], 0.6086003, tolerance = 1e-4)
  expect_equal(out$PRV_Raudenbush_Bryk[1], 0.6656534, tolerance = 1e-4)
})

test_that("r2_multilevel, errors", {
  expect_error(r2_multilevel(lm(mpg ~ wt, data = mtcars)))
  m <- lme4::lmer(
    Reaction ~ Days + (1 | Subject) + (1 | Days),
    data = lme4::sleepstudy
  )
  expect_error(r2_multilevel(m))
})
