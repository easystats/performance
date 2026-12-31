# variance of the fitted distribution, from the predicted probabilities
.pscl_variance <- function(model) {
  counts <- 0:1000
  prob <- stats::predict(model, type = "prob", at = counts)
  as.vector(prob %*% counts^2 - (prob %*% counts)^2)
}

test_that("overdispersion plot variance, pscl zeroinfl", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  for (count_dist in c("poisson", "geometric", "negbin")) {
    m <- pscl::zeroinfl(
      art ~ fem + mar + ment | ment,
      data = bioChemists,
      dist = count_dist
    )
    d <- data.frame(Predicted = stats::predict(m, type = "response"))
    expect_equal(
      .expected_variance(m, insight::model_info(m), d),
      .pscl_variance(m),
      tolerance = 1e-6,
      ignore_attr = TRUE
    )
  }
  # the plot data use this variance
  out <- .model_diagnostic_overdispersion(m)
  expect_equal(out$V, .pscl_variance(m), tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("overdispersion plot variance, glm.nb", {
  skip_if_not_installed("MASS")
  data(quine, package = "MASS")
  m <- MASS::glm.nb(Days ~ Sex + Age, data = quine)
  mu <- stats::fitted(m)
  # variance of the negative binomial distribution
  expected <- mu + mu^2 / m$theta
  d <- data.frame(Predicted = mu)
  expect_equal(
    .expected_variance(m, insight::model_info(m), d),
    expected,
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  # the plot data use this variance, if residuals are not simulated
  out <- .model_diagnostic_overdispersion(m, residual_type = "normal")
  expect_equal(out$V, expected, tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("overdispersion plot variance, pscl hurdle", {
  skip_if_not_installed("pscl")
  data(bioChemists, package = "pscl")
  for (count_dist in c("poisson", "geometric", "negbin")) {
    for (zero_dist in c("binomial", "negbin")) {
      m <- pscl::hurdle(
        art ~ fem + mar + ment | ment,
        data = bioChemists,
        dist = count_dist,
        zero.dist = zero_dist
      )
      d <- data.frame(Predicted = stats::predict(m, type = "response"))
      expect_equal(
        .expected_variance(m, insight::model_info(m), d),
        .pscl_variance(m),
        tolerance = 1e-6,
        ignore_attr = TRUE
      )
    }
  }
  # the plot data use this variance
  out <- .model_diagnostic_overdispersion(m)
  expect_equal(out$V, .pscl_variance(m), tolerance = 1e-6, ignore_attr = TRUE)
})
