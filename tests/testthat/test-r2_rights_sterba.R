skip_if_not_installed("lme4")

test_that("r2_rights_sterba, random slope", {
  m <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = lme4::sleepstudy)
  out <- r2_rights_sterba(m)
  # reference values: r2mlm::r2mlm_manual(..., clustermeancentered = FALSE)
  expect_equal(
    out$R2$R2,
    c(0.27851304, 0.08915267, 0.43165365, 0.36766572, 0.79931937),
    tolerance = 1e-4
  )
  expect_identical(out$R2$Measure, c("f", "v", "m", "fv", "fvm"))
  expect_equal(sum(out$Decomposition$Proportion), 1, tolerance = 1e-8)
  expect_equal(out$R2$R2[5], 1 - out$Decomposition$Proportion[4], tolerance = 1e-8)
})

test_that("r2_rights_sterba, random intercept", {
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  out <- r2_rights_sterba(m)
  expect_equal(
    out$R2$R2,
    c(0.2798856, 0, 0.4243698, 0.2798856, 0.7042555),
    tolerance = 1e-4
  )
})

test_that("r2_rights_sterba, errors", {
  m <- lme4::lmer(
    Reaction ~ Days + (1 | Subject) + (0 + Days | Subject),
    data = lme4::sleepstudy
  )
  expect_error(r2_rights_sterba(m))
  expect_error(r2_rights_sterba(lm(mpg ~ wt, data = mtcars)))
})

test_that("r2_rights_sterba uses the prior weights in the residual variance", {
  d <- lme4::sleepstudy
  d$w <- rep(1:6, 30)
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = d, weights = w)
  out <- r2_rights_sterba(m)
  vc <- as.data.frame(lme4::VarCorr(m))
  expect_equal(
    out$Decomposition$Variance[4],
    vc$vcov[vc$grp == "Residual"] * mean(1 / d$w),
    tolerance = 1e-8
  )
})
