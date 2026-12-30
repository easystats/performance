skip_if_not_installed("glmnet")

test_that("check_model() errors early for glmnet models", {
  skip_if(
    is.null(utils::getS3method(
      "model_info",
      "glmnet",
      optional = TRUE,
      envir = asNamespace("insight")
    )),
    "insight has no `model_info()` method for glmnet"
  )
  set.seed(1)
  x <- matrix(rnorm(200 * 5), 200)
  y <- rbinom(200, 1, plogis(x[, 1]))
  fit <- glmnet::glmnet(x, y, family = "binomial")
  expect_error(
    suppressWarnings(check_model(fit)),
    "None of the requested checks.*lognet"
  )
})
