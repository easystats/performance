test_that("r2 lm", {
  data(iris)
  model <- lm(Sepal.Length ~ Species + Petal.Length, data = iris)
  out <- r2(model)
  expect_equal(out$R2, c(R2 = 0.83672), tolerance = 1e-3)
  expect_equal(out$R2_adjusted, c(`adjusted R2` = 0.83337), tolerance = 1e-3)
})

test_that("r2 lm, ci", {
  data(iris)
  model <- lm(Sepal.Length ~ Species + Petal.Length, data = iris)
  out <- r2(model, ci = 0.95)
  expect_equal(
    out$R2,
    c(R2 = 0.83672, CI_low = 0.77725, CI_high = 0.87665),
    tolerance = 1e-3
  )
  expect_equal(
    out$R2_adjusted,
    c(`adjusted R2` = 0.83337, CI_low = 0.77282, CI_high = 0.87406),
    tolerance = 1e-3
  )
})

test_that("r2 glm", {
  data(mtcars)
  model <- glm(am ~ mpg, data = mtcars)
  out <- r2(model)
  expect_equal(out$R2, c(R2 = 0.3598), tolerance = 1e-3)
})

test_that("r2 glm, ci", {
  data(mtcars)
  model <- glm(am ~ mpg, data = mtcars)
  out <- r2(model, ci = 0.95)
  expect_equal(
    out$R2,
    c(R2 = 0.3598, CI_low = 0.09758, CI_high = 0.6066),
    tolerance = 1e-3
  )
})


# mgsv / gam --------------------------------------------------------

test_that("r2 - mgcv::gam", {
  skip_if_not_installed("mgcv")
  data(mtcars)
  model <- mgcv::gam(mpg ~ s(hp), data = mtcars)

  expect_equal(as.numeric(performance::r2(model)$R2), 0.7571925, tolerance = 0.01)
})


# glmmTMB, non-mixed --------------------------------------------------------

skip_if_not_installed("withr")
withr::with_environment(
  new.env(),
  test_that("r2 glmmTMB, no ranef", {
    skip_if_not_installed("glmmTMB", minimum_version = "1.1.10")
    data(Owls, package = "glmmTMB")

    # linear ---------------------------------------------------------------
    m <- glmmTMB::glmmTMB(NegPerChick ~ BroodSize + ArrivalTime, data = Owls)
    out <- r2(m)
    expect_equal(out$R2, 0.05597288, tolerance = 1e-3, ignore_attr = TRUE)
    # validate against lm
    m2 <- lm(NegPerChick ~ BroodSize + ArrivalTime, data = Owls)
    out2 <- r2(m2)
    expect_equal(out$R2, out2$R2, tolerance = 1e-3, ignore_attr = TRUE)

    # binomial -------------------------------------------------------------
    data(mtcars)
    m <- glmmTMB::glmmTMB(am ~ mpg, data = mtcars, family = binomial())
    out <- r2(m)
    expect_equal(out[[1]], 0.3677326, tolerance = 1e-3, ignore_attr = TRUE)
    # validate against glm
    m2 <- glm(am ~ mpg, data = mtcars, family = binomial())
    out2 <- r2(m2)
    expect_equal(out[[1]], out2[[1]], tolerance = 1e-3, ignore_attr = TRUE)

    # poisson --------------------------------------------------------------
    d <<- data.frame(
      counts = c(18, 17, 15, 20, 10, 20, 25, 13, 12),
      outcome = gl(3, 1, 9),
      treatment = gl(3, 3)
    )
    m <- glmmTMB::glmmTMB(counts ~ outcome + treatment, family = poisson(), data = d)
    out <- r2(m)
    expect_equal(out[[1]], 0.4557463, tolerance = 1e-3, ignore_attr = TRUE)
    # validate against glm
    m2 <- glm(counts ~ outcome + treatment, family = poisson(), data = d)
    out2 <- r2(m2)
    expect_equal(out[[1]], out2[[1]], tolerance = 1e-3, ignore_attr = TRUE)

    # compois --------------------------------------------------------------
    m <- glmmTMB::glmmTMB(
      counts ~ outcome + treatment,
      family = glmmTMB::compois(),
      data = d
    )
    out <- r2(m)
    expect_equal(out[[1]], 0.1261956, tolerance = 1e-3, ignore_attr = TRUE)

    # genpois --------------------------------------------------------------
    m <- glmmTMB::glmmTMB(
      counts ~ outcome + treatment,
      family = glmmTMB::genpois(),
      data = d
    )
    out <- r2(m)
    expect_equal(out[[1]], 0.1244158, tolerance = 1e-3, ignore_attr = TRUE)

    # zero-inflated --------------------------------------------------------------
    skip_if_not(packageVersion("glmmTMB") > "1.1.10")
    skip_if_not_installed("pscl")
    data(bioChemists, package = "pscl")
    m <- glmmTMB::glmmTMB(
      art ~ fem + mar + kid5 + ment,
      ziformula = ~ kid5 + phd,
      family = poisson(),
      data = bioChemists
    )
    out <- r2(m)
    expect_equal(out[[1]], 0.1797549, tolerance = 1e-3, ignore_attr = TRUE)
    # validate against pscl::zeroinfl
    m2 <- pscl::zeroinfl(
      art ~ fem + mar + kid5 + ment | kid5 + phd,
      data = bioChemists
    )
    out2 <- r2(m2)
    expect_equal(out[[1]], out2[[1]], tolerance = 1e-3, ignore_attr = TRUE)

    # Gamma --------------------------------------------------------------
    clotting <<- data.frame(
      u = c(5, 10, 15, 20, 30, 40, 60, 80, 100),
      lot1 = c(118, 58, 42, 35, 27, 25, 21, 19, 18),
      lot2 = c(69, 35, 26, 21, 18, 16, 13, 12, 12)
    )
    m <- suppressWarnings(glmmTMB::glmmTMB(
      lot1 ~ log(u),
      data = clotting,
      family = Gamma()
    ))
    out <- r2(m)
    expect_equal(out[[1]], 0.996103, tolerance = 1e-3, ignore_attr = TRUE)
    # validate against glm
    m2 <- glm(lot1 ~ log(u), data = clotting, family = Gamma())
    out2 <- r2(m2)
    expect_equal(out[[1]], out2[[1]], tolerance = 1e-3, ignore_attr = TRUE)
  })
)

test_that("r2() warns for non-mixed glmmTMB models with dispersion model, #435", {
  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(mpg ~ cyl, dispformula = ~cyl, data = mtcars)
  expect_warning(r2(m), "dispersion model")
  expect_silent(r2(m, verbose = FALSE))
  m0 <- glmmTMB::glmmTMB(mpg ~ cyl, data = mtcars)
  expect_silent(r2(m0))
})

test_that("r2() lm adjusted R2 estimators", {
  m <- lm(mpg ~ wt + hp + qsec, data = mtcars)
  # reference values from altR2::altR2()
  expect_equal(r2(m)$R2_adjusted, c(`adjusted R2` = 0.8170643), tolerance = 1e-6)
  expect_identical(
    r2(m, adjust = "fisher")$R2_adjusted,
    r2(m, adjust = "traditional")$R2_adjusted
  )
  expect_equal(
    r2(m, adjust = "olkin-pratt")$R2_adjusted,
    c(`adjusted R2` = 0.8269414),
    tolerance = 1e-6
  )
  expect_equal(
    r2(m, adjust = "pratt")$R2_adjusted,
    c(`adjusted R2` = 0.8267485),
    tolerance = 1e-6
  )
  expect_identical(
    r2(m, adjust = "population")$R2_adjusted,
    r2(m, adjust = "pratt-positive")$R2_adjusted
  )
  expect_identical(
    r2(m, adjust = "cross-validity")$R2_adjusted,
    r2(m, adjust = "browne")$R2_adjusted
  )
  expect_lt(r2(m, adjust = "cross-validity")$R2_adjusted, r2(m)$R2)
  expect_identical(r2(m, adjust = "pratt")$R2, r2(m)$R2)
  expect_identical(r2(summary(m), adjust = "pratt")$R2_adjusted, r2(m, adjust = "pratt")$R2_adjusted)
  expect_identical(r2(m, ci = 0.95, adjust = "pratt")$R2_adjusted[1], r2(m, adjust = "pratt")$R2_adjusted)
  # positive part
  set.seed(1)
  d <- data.frame(y = rnorm(15), x1 = rnorm(15), x2 = rnorm(15), x3 = rnorm(15))
  m2 <- lm(y ~ x1 + x2 + x3, data = d)
  expect_identical(unname(r2(m2, adjust = "population")$R2_adjusted), 0)
  expect_error(r2(m, adjust = "unknown"), regexp = "adjust")
})

test_that("r2() handles alternate adjustments for intercept-only models", {
  model <- lm(mpg ~ 1, data = mtcars)
  model_summary <- summary(model)
  alternatives <- c("olkin-pratt", "pratt", "population", "cross-validity")

  for (fit in list(model, model_summary)) {
    expect_identical(r2(fit)$R2_adjusted, c(`adjusted R2` = model_summary$adj.r.squared))
    for (adjust in alternatives) {
      result <- r2(fit, adjust = adjust)
      expect_identical(result$R2, c(R2 = model_summary$r.squared))
      expect_identical(result$R2_adjusted, c(`adjusted R2` = NA_real_))
    }
  }
})
