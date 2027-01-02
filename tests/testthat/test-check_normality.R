test_that("check_normality | afex", {
  skip_if_not(getRversion() >= "4.0.0")
  skip_if_not_installed("afex")

  data(obk.long, package = "afex")

  obk.long$treatment <- as.character(obk.long$treatment)
  suppressWarnings(suppressMessages({
    aM <- afex::aov_car(
      value ~ treatment * gender + Error(id / (phase * hour)),
      data = obk.long
    )

    aW <- afex::aov_car(value ~ Error(id / (phase * hour)), data = obk.long)

    aB <- afex::aov_car(value ~ treatment * gender + Error(id), data = obk.long)
  }))

  msg <- capture.output({
    pM <- check_normality(aM)
  })
  msg <- capture.output({
    pW <- check_normality(aW)
  })
  msg <- capture.output({
    pB <- check_normality(aB)
  })

  expect_equal(pM, 0.2054236, ignore_attr = TRUE, tolerance = 0.001)
  expect_equal(pW, 0.5496325, ignore_attr = TRUE, tolerance = 0.001)
  expect_equal(pB, 0.734765, ignore_attr = TRUE, tolerance = 0.001)
})

test_that("check_normality | glmmTMB", {
  skip_if_not_installed("glmmTMB")
  skip_if_not(getRversion() >= "4.0.0")

  data("Salamanders", package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ mined + spp + (1 | site),
    family = poisson,
    data = Salamanders
  )

  out <- check_normality(m, effects = "random")
  expect_identical(attributes(out)$re_groups, "site: (Intercept)")
  expect_equal(as.vector(out), 0.698457693553405, tolerance = 1e-3)

  expect_message(
    {
      out <- check_normality(m, effects = "fixed")
    },
    "for linear models"
  )
  expect_null(out)
})


test_that("check_normality | simulated residuals", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  res <- simulate_residuals(m)
  out <- check_normality(res)

  expect_equal(
    as.numeric(out),
    0.1457543,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  expect_identical(
    capture.output(print(out)),
    "OK: residuals appear as normally distributed (p = 0.146)."
  )

  m <- lm(mpg ~ wt + cyl + gear + disp, data = mtcars)
  out <- check_normality(m)
  expect_equal(
    as.numeric(out),
    0.2303071,
    tolerance = 1e-3,
    ignore_attr = TRUE
  )
  expect_identical(
    capture.output(print(out)),
    "OK: residuals appear as normally distributed (p = 0.230)."
  )
})

test_that("check_normality | use ks-test for large n", {
  skip_on_cran()
  set.seed(1234)
  d <- data.frame(y = rnorm(50000), x = rnorm(50000, mean = 10, 3))
  m <- lm(y ~ x, data = d)
  out <- check_normality(m)
  expect_identical(
    substr(capture.output(print(out)), 1, 10),
    "OK: residu"
  )
})


test_that("check_normality | Q-Q data attribute", {
  # see#548: the Q-Q data are signed residuals on a normal Q-Q plot for
  # linear models and absolute residuals on a half-normal plot otherwise
  expect_qq <- function(out, model, qq_type) {
    qq <- attributes(out)$qq
    expect_s3_class(qq, "data.frame")
    expect_named(qq, c("x", "y", "Index"))
    expect_identical(attributes(qq)$qq_type, qq_type)
    expect_identical(
      qq,
      .model_diagnostic_qq(model, model_info = insight::model_info(model), verbose = FALSE)
    )
    if (qq_type == "normal") {
      expect_true(any(qq$y < 0))
    } else {
      expect_true(all(qq$y >= 0))
    }
  }

  m_lm <- lm(mpg ~ wt, data = mtcars)
  out <- check_normality(m_lm)
  expect_qq(out, m_lm, "normal")
  # the test still uses standardized residuals
  expect_equal(
    as.vector(out),
    stats::shapiro.test(stats::rstandard(m_lm))$p.value,
    tolerance = 1e-10
  )

  m_gauss <- glm(mpg ~ wt, data = mtcars)
  out <- suppressMessages(check_normality(m_gauss))
  expect_qq(out, m_gauss, "normal")
  expect_equal(attributes(out)$qq$y, sort(stats::rstudent(m_gauss)), ignore_attr = TRUE)

  m_gamma <- glm(mpg ~ wt, family = Gamma(link = "log"), data = mtcars)
  out <- suppressMessages(check_normality(m_gamma))
  expect_qq(out, m_gamma, "halfnormal")

  m_pois <- glm(carb ~ wt, family = poisson, data = mtcars)
  out <- suppressMessages(check_normality(m_pois))
  expect_qq(out, m_pois, "halfnormal")
})


test_that("check_normality | Q-Q data attribute, gam", {
  skip_if_not_installed("mgcv")
  m_gauss <- mgcv::gam(mpg ~ s(wt), data = mtcars)
  out <- suppressMessages(check_normality(m_gauss))
  expect_identical(attributes(attributes(out)$qq)$qq_type, "normal")

  m_pois <- mgcv::gam(carb ~ s(wt), family = poisson, data = mtcars)
  out <- suppressMessages(check_normality(m_pois))
  expect_identical(attributes(attributes(out)$qq)$qq_type, "halfnormal")
  expect_true(all(attributes(out)$qq$y >= 0))
  expect_identical(nrow(attributes(out)$qq), nrow(mtcars))

  m_bin <- mgcv::gam(am ~ s(wt, k = 4), family = binomial, data = mtcars)
  out <- suppressMessages(check_normality(m_bin))
  expect_identical(attributes(attributes(out)$qq)$qq_type, "halfnormal")
  expect_true(all(attributes(out)$qq$y >= 0))
})


test_that("check_normality | Q-Q data attribute, mixed models", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  out <- check_normality(m)
  qq <- attributes(out)$qq
  expect_identical(attributes(qq)$qq_type, "normal")
  expect_equal(qq$y, sort(stats::residuals(m)), ignore_attr = TRUE)
  # the test still uses studentized residuals
  expect_equal(
    as.vector(out),
    stats::shapiro.test(stats::rstudent(m))$p.value,
    tolerance = 1e-10
  )

  # random effects keep their own Q-Q data
  out <- check_normality(m, effects = "random")
  expect_null(attributes(out)$qq)
  expect_false(is.null(attributes(out)$re_qq))
})


test_that("check_normality | Q-Q data attribute, glmmTMB", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  m <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  out <- check_normality(m)
  qq <- attributes(out)$qq
  expect_identical(attributes(qq)$qq_type, "normal")
  expect_true(any(qq$y < 0))
  expect_equal(qq$y, sort(stats::residuals(m, type = "deviance")), ignore_attr = TRUE)
})


test_that("check_normality | Q-Q data attribute, afex", {
  skip_if_not_installed("afex")
  data(obk.long, package = "afex")
  suppressWarnings(suppressMessages({
    m <- afex::aov_car(value ~ treatment * gender + Error(id), data = obk.long)
  }))
  out <- suppressMessages(check_normality(m))
  expect_identical(attributes(attributes(out)$qq)$qq_type, "normal")
})


test_that("check_normality | no Q-Q data attribute for other inputs", {
  set.seed(123)
  out <- check_normality(rnorm(50))
  expect_null(attributes(out)$qq)

  skip_if_not_installed("DHARMa")
  m <- glm(carb ~ wt, family = poisson, data = mtcars)
  out <- check_normality(simulate_residuals(m))
  expect_null(attributes(out)$qq)
})


test_that("check_normality | returns NULL if the test is not available", {
  msg <- "test for normality is not available"
  # fewer than three values, or identical values
  m <- lm(mpg ~ 1, data = mtcars[1:2, ])
  expect_message(expect_null(check_normality(m)), msg)
  expect_message(expect_null(check_normality(c(1, 2))), msg)
  expect_message(expect_null(check_normality(rep(1, 10))), msg)

  # a grouping factor with two levels
  skip_if_not_installed("lme4")
  m <- suppressMessages(lme4::lmer(mpg ~ wt + (1 | am), data = mtcars))
  expect_message(
    expect_null(check_normality(m, effects = "random")),
    "am:\\s+\\(Intercept\\)"
  )
  expect_s3_class(check_normality(m), "check_normality")
})


test_that("check_normality | labels if a test is not available for some random effects", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  sleepstudy$half <- factor(sleepstudy$Days > 4)
  m <- suppressWarnings(glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | half) + (1 | Subject),
    data = sleepstudy
  ))
  expect_message(
    {
      out <- check_normality(m, effects = "random")
    },
    "half:\\s+\\(Intercept\\)"
  )
  re <- glmmTMB::ranef(m)$cond$Subject[[1]]
  expect_equal(as.vector(out), stats::shapiro.test(re)$p.value, tolerance = 1e-6)
  expect_identical(attributes(out)$re_groups, "Subject: (Intercept)")
  expect_length(attributes(out)$statistic, 1)

  # model without random effects
  m <- glmmTMB::glmmTMB(Reaction ~ Days, data = sleepstudy)
  expect_message(
    expect_null(check_normality(m, effects = "random")),
    "random effects of the model are not available"
  )
})
