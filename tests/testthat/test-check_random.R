test_that("check_random, lme4 linear model", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(Penicillin, package = "lme4")
  m <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  out <- check_random(m)
  expect_s3_class(out, "check_random")
  expect_identical(out$Term, c("(1 | plate)", "(1 | sample)"))
  expect_identical(out$df, c(1, 1))

  # compare with the likelihood ratio test of lme4 (ML fits)
  full <- lme4::refitML(m)
  no_plate <- lme4::lmer(diameter ~ 1 + (1 | sample), data = Penicillin, REML = FALSE)
  ref <- suppressMessages(stats::anova(no_plate, full))
  expect_equal(out$Chi2[1], ref$Chisq[2], tolerance = 1e-4)
  expect_equal(out$p[1], ref$`Pr(>Chisq)`[2], tolerance = 1e-4)
  expect_equal(out$p_boundary, out$p / 2, tolerance = 1e-8)
  expect_output(print(out), "random effects")
})

test_that("check_random reports failed refits with multiple random effects terms", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  withr::local_options(width = 100L)
  data(Penicillin, package = "lme4")
  refit_data <- Penicillin
  model <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = refit_data)
  rm(refit_data)

  expect_error(
    check_random(model),
    "Could not refit the model without the random effects term \\(1 \\| plate\\)"
  )
})

test_that("check_random, single term and random slopes", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("reformulas")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  out <- check_random(m)
  # reduced model is a linear model fitted by ML
  lm_ll <- as.numeric(stats::logLik(lm(Reaction ~ Days, data = sleepstudy)))
  expect_equal(out$LogLik_reduced, lm_ll, tolerance = 1e-8)
  expect_lt(out$p, 1e-10)

  m2 <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  out2 <- check_random(m2)
  expect_identical(out2$df, 3)
  expect_identical(out2$p_boundary, out2$p)
})

test_that("check_random, glmer and glmmTMB", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("reformulas")
  data(cbpp, package = "lme4")
  m <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = cbpp,
    family = binomial
  )
  out <- check_random(m)
  glm_ll <- as.numeric(stats::logLik(
    glm(cbind(incidence, size - incidence) ~ period, data = cbpp, family = binomial)
  ))
  expect_equal(out$LogLik_reduced, glm_ll, tolerance = 1e-8)
  expect_lt(out$p, 0.001)

  data(Penicillin, package = "lme4")
  t1 <- glmmTMB::glmmTMB(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  out_tmb <- check_random(t1)
  m3 <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  expect_equal(out_tmb$Chi2, check_random(m3)$Chi2, tolerance = 1e-3)
})

test_that("check_random, errors", {
  expect_error(check_random(lm(mpg ~ wt, data = mtcars)), regex = "supports")
})
