skip_on_cran()
skip_if_not_installed("gamm4")
skip_if_not_installed("lme4")
skip_if_not_installed("mgcv")

test_that("r2() for gamm4 models with random effects", {
  m <- suppressWarnings(gamm4::gamm4(
    Sepal.Length ~ s(Sepal.Width),
    random = ~ (1 | Species),
    data = iris
  ))
  out <- r2(m)
  expect_s3_class(out, "r2_nakagawa")
  expect_named(out, c("R2_conditional", "R2_marginal"))
  # equals 1 - SSE / SST of the conditional predictions, i.e. close to the R2
  # of the equivalent model with a random-effect smooth (0.72)
  expect_equal(unname(out$R2_conditional), 0.724, tolerance = 1e-2)
  expect_equal(unname(out$R2_marginal), 0.177, tolerance = 1e-2)
  expect_lt(out$R2_marginal, out$R2_conditional)
})

test_that("r2() for gamm4 models without random effects", {
  m <- gamm4::gamm4(mpg ~ s(hp), data = mtcars)
  out <- r2(m)
  expect_named(out, "R2")
  expect_equal(unname(out$R2), 0.7627, tolerance = 1e-3)
})

test_that("r2() for non-Gaussian gamm4 models and mgcv::gamm", {
  set.seed(1)
  d <- data.frame(g = gl(10, 20), x = rnorm(200))
  d$y <- rpois(200, exp(0.3 + 0.5 * sin(d$x) + rnorm(10, 0, 0.5)[d$g]))
  m <- suppressWarnings(gamm4::gamm4(y ~ s(x), random = ~ (1 | g), family = poisson, data = d))
  out <- r2(m)
  expect_lt(out$R2_marginal, out$R2_conditional)
  expect_gt(out$R2_conditional, 0)

  m4 <- suppressWarnings(gamm4::gamm4(
    Sepal.Length ~ s(Sepal.Width),
    random = ~ (1 | Species),
    data = iris
  ))
  mg <- suppressWarnings(mgcv::gamm(
    Sepal.Length ~ s(Sepal.Width),
    random = list(Species = ~1),
    data = iris
  ))
  expect_equal(unlist(r2(mg)), unlist(r2(m4)), tolerance = 1e-2)
})

test_that("model_performance() for gamm4 models", {
  m <- suppressWarnings(gamm4::gamm4(
    Sepal.Length ~ s(Sepal.Width),
    random = ~ (1 | Species),
    data = iris
  ))
  out <- model_performance(m)
  expect_named(
    out,
    c("AIC", "AICc", "BIC", "R2_conditional", "R2_marginal", "RMSE", "Sigma")
  )
  expect_equal(out$R2_conditional, 0.724, tolerance = 1e-2)
  expect_equal(out$AIC, 202.7, tolerance = 1e-2)

  m0 <- gamm4::gamm4(mpg ~ s(hp), data = mtcars)
  expect_named(
    model_performance(m0),
    c("AIC", "AICc", "BIC", "R2", "RMSE", "Sigma")
  )
})

test_that("check_model() for gamm4 and gamm models", {
  skip_if_not_installed("see", minimum_version = "0.9.1")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("patchwork")

  m <- suppressWarnings(gamm4::gamm4(
    Sepal.Length ~ s(Sepal.Width),
    random = ~ (1 | Species),
    data = iris
  ))
  out <- suppressWarnings(check_model(m, verbose = FALSE))
  expect_s3_class(out, "check_model")
  # smooth terms are no random effects
  expect_named(out$REQQ, "Species")

  m0 <- gamm4::gamm4(mpg ~ s(hp), data = mtcars)
  out <- suppressWarnings(check_model(m0, verbose = FALSE))
  expect_s3_class(out, "check_model")
  expect_null(out$REQQ)

  mg <- suppressWarnings(mgcv::gamm(
    Sepal.Length ~ s(Sepal.Width),
    random = list(Species = ~1),
    data = iris
  ))
  expect_s3_class(suppressWarnings(check_model(mg, verbose = FALSE)), "check_model")
})
