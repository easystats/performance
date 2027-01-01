test_that("r2_prediction() is invariant to the intercept parameterization", {
  data <- mtcars
  data$M <- model.matrix(~ 1 + hp, data = data)
  m1 <- lm(mpg ~ 1 + hp, data = data)
  m2 <- lm(mpg ~ 0 + M, data = data)

  # summary.lm() uses a different formula without intercept term
  expect_gt(abs(r2(m1)$R2 - r2(m2)$R2), 0.3)

  expect_equal(r2_prediction(m1)$R2, r2_prediction(m2)$R2, ignore_attr = TRUE)
  expect_equal(unname(r2_prediction(m1)$R2), summary(m1)$r.squared, tolerance = 1e-8)
  expect_equal(
    r2_prediction(m1, method = "correlation")$R2,
    r2_prediction(m1)$R2,
    ignore_attr = TRUE
  )
  expect_s3_class(r2_prediction(m1), "r2_generic")
  expect_output(print(r2_prediction(m1)), "prediction R2")
})

test_that("r2_prediction() for glm and methods", {
  m <- glm(count ~ spray, data = InsectSprays, family = poisson())
  y <- InsectSprays$count
  y_hat <- predict(m, type = "response")
  expect_equal(
    r2_prediction(m)$R2,
    1 - var(y - y_hat) / var(y),
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_equal(
    r2_prediction(m, method = "correlation")$R2,
    cor(y, y_hat)^2,
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_error(r2_prediction(m, method = "foo"))
})
