skip_on_cran()
skip_if_not_installed("sdmTMB")
skip_if_not_installed("DHARMa", minimum_version = "0.4.7")

test_that("sdmTMB models are supported", {
  data(pcod_2011, package = "sdmTMB")
  set.seed(123)
  m <- sdmTMB::sdmTMB(
    density ~ depth_scaled + I(depth_scaled^2),
    data = pcod_2011,
    mesh = sdmTMB::make_mesh(pcod_2011, c("X", "Y"), cutoff = 30),
    family = sdmTMB::tweedie(),
    spatial = "on"
  )

  # simulate() returns a matrix, check_predictions() needs a data frame
  pp <- check_predictions(m, iterations = 5)
  expect_s3_class(pp, "performance_pp_check")
  expect_identical(dim(pp), c(nrow(pcod_2011), 6L))
  expect_identical(colnames(pp), c(paste0("sim_", 1:5), "y"))

  # simulated residuals and overdispersion test
  set.seed(123)
  out <- check_overdispersion(m)
  expect_true(isTRUE(attr(out, "simulated")))
  expect_true(out$dispersion_ratio > 0)
  expect_gte(out$p_value, 0)
  expect_lte(out$p_value, 1)

  set.seed(123)
  sr <- simulate_residuals(m, iterations = 20)
  expect_s3_class(sr, "performance_simres")
  expect_length(residuals(sr), nrow(pcod_2011))

  # the other helpers work
  expect_s3_class(model_performance(m), "performance_model")
  expect_s3_class(r2(m), "r2_generic")
})
