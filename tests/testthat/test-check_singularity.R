test_that("check_singularity, lme4", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  set.seed(123)
  sleepstudy$mygrp <- sample.int(5, size = 180, replace = TRUE)
  sleepstudy$mysubgrp <- NA
  for (i in 1:5) {
    filter_group <- sleepstudy$mygrp == i
    sleepstudy$mysubgrp[filter_group] <-
      sample.int(30, size = sum(filter_group), replace = TRUE)
  }

  model <- suppressMessages(lme4::lmer(
    Reaction ~ Days + (1 | mygrp / mysubgrp) + (1 | Subject),
    data = sleepstudy
  ))
  expect_true(check_singularity(model))

  # term-wise
  out <- check_singularity(model, check = "terms")
  expect_identical(
    out,
    c(`mysubgrp:mygrp` = TRUE, Subject = FALSE, mygrp = FALSE)
  )
})


test_that("check_singularity, nlme", {
  skip_on_cran()
  skip_if_not_installed("nlme")

  data(Pixel, package = "nlme")
  model <- nlme::lme(pixel ~ day, random = ~ 1 | Dog / Side, data = Pixel)

  expect_false(check_singularity(model))

  data(Orthodont, package = "nlme")
  negative_model <- nlme::lme(distance ~ age, random = ~ 1 | Subject, data = Orthodont)
  negative_model$modelStruct$reStruct[[1]] <- structure(
    matrix(-1, nrow = 1, dimnames = list("(Intercept)", "(Intercept)")),
    class = c("fake_pdMat", "matrix")
  )

  expect_false(check_singularity(negative_model))
})


test_that("check_singularity", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  set.seed(101)
  dd <- expand.grid(x = factor(1:6), f = factor(1:20), rep = 1:5)
  dd$y <- glmmTMB::simulate_new(
    ~ 1 + (x | f),
    newdata = dd,
    newparam = list(
      beta = 0,
      theta = rep(0, 21),
      betadisp = 0
    )
  )[[1]]
  expect_warning(expect_warning({
    m2 <- glmmTMB::glmmTMB(y ~ 1 + (x | f), data = dd, REML = FALSE)
  }))
  expect_true(check_singularity(m2))

  data(Salamanders, package = "glmmTMB")
  m <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    data = Salamanders[Salamanders$count > 0, , drop = FALSE],
    family = glmmTMB::truncated_nbinom2(),
    ziformula = ~ spp + (1 | site),
    dispformula = ~ spp + (1 | site)
  ))
  out <- check_singularity(m, check = "terms")
  expect_identical(
    out,
    list(
      cond = c(`1 | site` = TRUE),
      zi = c(`1 | site` = TRUE),
      disp = c(`1 | site` = TRUE)
    )
  )
})


test_that("check_singularity does not depend on the unit of the outcome", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  sleepstudy$g <- factor(rep(1:5, 36))

  for (unit in c(1e-6, 1e-3, 1, 1000)) {
    sleepstudy$y <- sleepstudy$Reaction * unit
    slopes <- lme4::lmer(y ~ Days + (Days | Subject), data = sleepstudy)
    expect_false(check_singularity(slopes))
    zero <- suppressMessages(
      lme4::lmer(y ~ Days + (1 | Subject) + (1 | g), data = sleepstudy)
    )
    expect_identical(
      check_singularity(zero, check = "terms"),
      c(Subject = FALSE, g = TRUE)
    )
  }

  # three correlated random effects with small variances, not singular
  sleepstudy$y <- sleepstudy$Reaction / 1000
  m <- lme4::lmer(y ~ Days + (poly(Days, 2) | Subject), data = sleepstudy)
  expect_identical(check_singularity(m), lme4::isSingular(m))

  # R2 and ICC use the same check
  ms <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = sleepstudy)
  s <- lme4::lmer(y ~ Days + (Days | Subject), data = sleepstudy)
  expect_equal(r2(s), r2(ms), tolerance = 1e-4)
  expect_equal(icc(s), icc(ms), tolerance = 1e-4)
})


test_that("check_singularity does not depend on the unit of the outcome, glmmTMB", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  data(sleepstudy, package = "lme4")
  sleepstudy$y <- sleepstudy$Reaction / 1000

  m <- glmmTMB::glmmTMB(y ~ Days + (Days | Subject), data = sleepstudy)
  expect_false(check_singularity(m))
  # the residual variance is not constant
  m <- glmmTMB::glmmTMB(
    y ~ Days + (Days | Subject),
    dispformula = ~Days,
    data = sleepstudy
  )
  expect_false(check_singularity(m))
  # the residual variance is fixed close to zero
  sleepstudy$obs <- factor(seq_len(nrow(sleepstudy)))
  m <- glmmTMB::glmmTMB(
    y ~ Days + (Days | Subject) + (1 | obs),
    dispformula = ~0,
    data = sleepstudy
  )
  expect_false(check_singularity(m))
})


test_that("check_singularity does not depend on the unit of the outcome, Gamma", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  set.seed(4)
  d <- data.frame(
    g = factor(rep(1:20, each = 15)),
    h = factor(rep(1:5, 60)),
    x = rnorm(300)
  )
  mu <- 20 + 2 * d$x + rnorm(20, sd = 3)[d$g]
  outcome <- rgamma(300, shape = 25, rate = 25 / mu)

  # sigma() is a dispersion parameter, which does not have the unit of `y`
  for (unit in c(1, 1e-3, 1e-6)) {
    d$y <- outcome * unit
    m <- suppressWarnings(suppressMessages(lme4::glmer(
      y ~ x + (1 | g) + (1 | h),
      data = d,
      family = Gamma(link = "identity"),
      start = list(fixef = c(20, 2) * unit)
    )))
    expect_identical(check_singularity(m, check = "terms"), c(g = FALSE, h = TRUE))
  }
})
