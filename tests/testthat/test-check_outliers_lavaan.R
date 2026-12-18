skip_on_cran()
skip_if_not_installed("lavaan")
skip_if_not_installed("influence.SEM")

test_that("check_outliers() computes Cook's distance for lavaan models", {
  hs <- lavaan::HolzingerSwineford1939[1:40, c("x1", "x2", "x3", "x4")]
  syntax <- "f =~ x1 + x2 + x3 + x4"
  fit <- lavaan::cfa(syntax, data = hs)

  out <- check_outliers(fit)
  expect_s3_class(out, "check_outliers")
  expect_length(out, nrow(hs))

  dat <- attributes(out)$data
  expect_false(anyNA(dat$Distance_Cook))
  expect_identical(
    which(out),
    which(dat$Distance_Cook > attributes(out)$threshold$cook)
  )

  # same distances as influence.SEM::genCookDist()
  expected <- suppressWarnings(influence.SEM::genCookDist(syntax, data = hs))
  expect_equal(dat$Distance_Cook, as.numeric(expected), tolerance = 1e-3)

  # generalized Cook's distance is not divided by the number of parameters
  n_params <- lavaan::fitMeasures(fit, "npar")[[1]]
  expect_equal(
    attributes(out)$threshold$cook,
    n_params * stats::qf(0.5, n_params, nrow(hs) - n_params),
    ignore_attr = TRUE
  )
})

test_that("check_outliers() for lavaan models with several groups errors", {
  fit <- lavaan::cfa(
    "f =~ x1 + x2 + x3",
    data = lavaan::HolzingerSwineford1939,
    group = "school"
  )
  expect_error(check_outliers(fit), "single group")
})
