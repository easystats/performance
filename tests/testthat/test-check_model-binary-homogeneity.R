skip_if_not_installed("see", minimum_version = "0.9.1")

test_that("check_model omits the homogeneity panel for binary models", {
  data(mtcars)
  m <- glm(am ~ wt, data = mtcars, family = binomial)

  checks <- check_model(m, residual_type = "normal", verbose = FALSE)
  expect_false("HOMOGENEITY" %in% names(checks))
  expect_true("BINNED_RESID" %in% names(checks))
})

test_that("check_model tells when the homogeneity panel is requested for binary models", {
  data(mtcars)
  m <- glm(am ~ wt, data = mtcars, family = binomial)

  expect_message(
    check_model(m, check = c("homogeneity", "binned_residuals")),
    "binned residuals"
  )
  checks <- suppressMessages(
    check_model(m, check = c("homogeneity", "binned_residuals"))
  )
  expect_named(checks, "BINNED_RESID")

  for (check in list("homogeneity", c("homogeneity", "normality"))) {
    expect_error(
      expect_message(
        check_model(m, check = check),
        "homogeneity of variance plot is not shown"
      ),
      "None of the requested checks"
    )
  }
})

test_that("check_model keeps the homogeneity panel for binomial trials and counts", {
  data(mtcars)
  d <- data.frame(
    successes = c(2, 5, 9, 14, 18),
    failures = c(18, 15, 11, 6, 2),
    x = 1:5
  )
  m <- glm(cbind(successes, failures) ~ x, data = d, family = binomial)
  checks <- check_model(m, check = "homogeneity", verbose = FALSE)
  expect_named(checks, "HOMOGENEITY")

  m <- glm(carb ~ wt, data = mtcars, family = poisson)
  checks <- check_model(m, check = "homogeneity", verbose = FALSE)
  expect_named(checks, "HOMOGENEITY")
})
