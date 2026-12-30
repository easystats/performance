test_that("normality checks retain their test statistic", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  expected <- stats::shapiro.test(stats::rstandard(model))
  result <- check_normality(model)
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)

  values <- stats::qnorm(seq(from = 0.001, to = 0.999, length.out = 5000))
  expected <- stats::ks.test(values, "pnorm", mean = mean(values), sd = sd(values))
  result <- check_normality(values)
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)
})

test_that("normality statistics follow the order of random effects", {
  skip_if_not_installed("lme4")
  model <- lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  effects <- lme4::ranef(model)$Subject
  result <- check_normality(model, effects = "random")

  expect_identical(
    as.numeric(result),
    vapply(effects, function(x) stats::shapiro.test(x)$p.value, numeric(1)) |> unname()
  )
  expect_identical(
    unname(attr(result, "statistic")),
    vapply(effects, function(x) stats::shapiro.test(x)$statistic, numeric(1)) |> unname()
  )
})

test_that("heteroscedasticity checks retain the Breusch-Pagan statistic and df", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  squared_residuals <- stats::residuals(model)^2
  scaled <- squared_residuals / mean(squared_residuals)
  expected <- sum((scaled - mean(scaled))^2) *
    stats::cor(scaled, stats::fitted(model))^2 /
    2
  result <- check_heteroscedasticity(model)

  expect_equal(
    as.numeric(result),
    stats::pchisq(expected, df = 1, lower.tail = FALSE),
    tolerance = 1e-12
  )
  expect_equal(attr(result, "statistic"), c(BP = expected), tolerance = 1e-12)
  expect_identical(attr(result, "df"), c(df = 1L))
})

test_that("autocorrelation checks retain the Durbin-Watson statistic", {
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  residuals <- stats::residuals(model)
  expected <- sum(diff(residuals)^2) / sum(residuals^2)
  result <- check_autocorrelation(model)

  expect_equal(attr(result, "statistic"), c(DW = expected), tolerance = 1e-12)
})

test_that("homogeneity checks retain statistics and degrees of freedom", {
  model <- lm(len ~ supp, data = ToothGrowth)
  expected <- stats::bartlett.test(len ~ supp, data = ToothGrowth)
  result <- check_homogeneity(model)
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)
  expect_identical(attr(result, "df"), expected$parameter)

  expected <- stats::fligner.test(len ~ supp, data = ToothGrowth)
  result <- check_homogeneity(model, method = "fligner")
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)
  expect_identical(attr(result, "df"), expected$parameter)
})

test_that("Levene checks retain the two degrees of freedom", {
  skip_if_not_installed("car")
  model <- lm(len ~ supp, data = ToothGrowth)
  expected <- car::leveneTest(model)
  result <- check_homogeneity(model, method = "levene")

  expect_identical(as.numeric(result), expected[1, "Pr(>F)"])
  expect_identical(attr(result, "statistic"), c(F = expected[1, "F value"]))
  expect_identical(
    attr(result, "df"),
    c("num df" = expected[1, "Df"], "denom df" = expected[2, "Df"])
  )
})

test_that("homogeneity checks reject unsupported test methods", {
  model <- lm(len ~ supp, data = ToothGrowth)
  expect_error(check_homogeneity(model, method = "levne"), "method")
})

test_that("sphericity statistics follow the same terms as the p-values", {
  skip_if_not_installed("afex")
  data("obk.long", package = "afex", envir = environment())
  model <- suppressMessages(afex::aov_car(
    value ~ Error(id / (phase * hour)),
    data = obk.long
  ))
  expected <- summary(
    model$Anova,
    multivariate = FALSE,
    univariate = TRUE
  )$sphericity.tests
  result <- check_sphericity(model)

  expect_identical(as.numeric(result), unname(expected[, 2]))
  expect_identical(attr(result, "statistic"), expected[, 1])
})

test_that("simulated residual checks retain their test statistics", {
  skip_if_not_installed("DHARMa", minimum_version = "0.5.2")
  model <- lm(mpg ~ wt + cyl, data = mtcars)
  simulated <- simulate_residuals(model)
  time <- seq_len(nobs(model))

  expected <- suppressWarnings(stats::ks.test(stats::residuals(simulated), "punif"))
  result <- check_residuals(simulated)
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)

  expected <- DHARMa::testTemporalAutocorrelation(simulated, time = time, plot = FALSE)
  result <- check_autocorrelation(simulated, time = time)
  expect_identical(as.numeric(result), expected$p.value)
  expect_identical(attr(result, "statistic"), expected$statistic)
})
