test_that("mgcv::gam", {
  skip_if_not_installed("mgcv")
  model <- mgcv::gam(mpg ~ s(hp), data = mtcars)

  out <- model_performance(model)
  expect_equal(
    out,
    data.frame(
      AIC = 168.696946079216,
      AICc = 170.664160555419,
      BIC = 175.466446314585,
      R2 = 0.757192545893888,
      RMSE = 2.92303700585394,
      Sigma = 3.10378496459189
    ),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})
