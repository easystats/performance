skip_if_not_installed("glmnet")

test_that("check_model() errors early for glmnet models", {
  set.seed(1)
  x <- matrix(rnorm(200 * 5), 200)
  y <- rbinom(200, 1, plogis(x[, 1]))
  fit <- glmnet::glmnet(x, y, family = "binomial")
  expect_error(
    suppressWarnings(check_model(fit)),
    "None of the requested checks.*lognet"
  )
})
