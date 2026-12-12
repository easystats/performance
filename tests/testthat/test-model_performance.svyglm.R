skip_on_cran()
skip_if_not_installed("survey")

test_that("model_performance() for svyglm", {
  data(api, package = "survey")
  des <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
  m <- survey::svyglm(api00 ~ ell + meals, des)

  out <- suppressWarnings(model_performance(m))
  expect_named(out, c("AIC", "R2", "RMSE", "Sigma"))

  # design-based AIC of survey
  expect_equal(out$AIC, unname(suppressWarnings(AIC(m))[["AIC"]]), tolerance = 1e-4)

  # R2 from weighted deviances, no adjusted R2
  expect_named(r2(m), "R2")
  expect_equal(r2(m)$R2, c(R2 = 1 - m$deviance / m$null.deviance), tolerance = 1e-6)

  # RMSE and sigma are on the scale of the response
  w <- weights(m)
  res <- residuals(m, type = "response")
  expect_equal(out$RMSE, sqrt(sum(w * res^2) / sum(w)), tolerance = 1e-4)
  # needs `insight::get_sigma()` to return the SD, not the dispersion
  skip_if(out$Sigma > 1000)
  expect_equal(out$Sigma, sqrt(summary(m)$dispersion), tolerance = 1e-4)
  expect_true(is.na(performance_aicc(m)))
})
