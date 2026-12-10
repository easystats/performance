skip_on_cran()
skip_if_not_installed("quantreg")

test_that("r2 for rq is Koenker-Machado R1", {
  tau <- 0.25
  m <- suppressWarnings(quantreg::rq(mpg ~ wt + hp, tau = tau, data = mtcars))
  m0 <- suppressWarnings(quantreg::rq(mpg ~ 1, tau = tau, data = mtcars))
  check_loss <- function(u) sum(u * (tau - (u < 0)))
  expected <- 1 - check_loss(stats::resid(m)) / check_loss(stats::resid(m0))
  expect_equal(expected, 0.6087, tolerance = 1e-3)

  out <- suppressWarnings(r2(m))
  expect_equal(as.numeric(out$R1), expected, tolerance = 1e-6)
  expect_identical(names(out$R1), "R1 (Koenker-Machado)")

  mp <- suppressWarnings(model_performance(m))
  expect_named(mp, c("AIC", "BIC", "R1", "RMSE", "Sigma"))
  expect_equal(mp$R1, expected, tolerance = 1e-6)
})

test_that("r2 for rqs gives one value per tau", {
  taus <- c(0.25, 0.5)
  m <- suppressWarnings(quantreg::rq(mpg ~ wt, tau = taus, data = mtcars))
  out <- suppressWarnings(r2(m))
  expected <- vapply(
    taus,
    function(tau) {
      fit <- suppressWarnings(quantreg::rq(mpg ~ wt, tau = tau, data = mtcars))
      null <- suppressWarnings(quantreg::rq(mpg ~ 1, tau = tau, data = mtcars))
      1 - fit$rho / null$rho
    },
    numeric(1)
  )
  expect_equal(as.numeric(out$R1), expected, tolerance = 1e-6)
})
