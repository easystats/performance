# OUTLIERS, INFLUENTIAL and Cook's distance need `hatvalues()` for nls models
skip_if_no_hatvalues_nls <- function() {
  skip_if_not(
    getRversion() >= "4.4.0" &&
      !is.null(getS3method("hatvalues", "nls", optional = TRUE))
  )
}

dnase1 <- subset(DNase, Run == 1)
m <- nls(density ~ SSlogis(log(conc), Asym, xmid, scal), data = dnase1)

test_that("check_model() returns all panels for nls (#327)", {
  skip_if_no_hatvalues_nls()
  skip_if_not_installed("see")
  out <- check_model(m)
  expect_true(all(
    c("QQ", "NORM", "NCV", "HOMOGENEITY", "OUTLIERS", "INFLUENTIAL", "PP_CHECK") %in% names(out)
  ))
  expect_identical(nrow(out$HOMOGENEITY), nrow(dnase1))
  expect_true(all(is.finite(out$HOMOGENEITY$y)))
  expect_identical(nrow(out$INFLUENTIAL), nrow(dnase1))
  expect_no_error(plot(out))
})

test_that("check_outliers() works for nls (#327)", {
  skip_if_no_hatvalues_nls()
  out <- check_outliers(m)
  expect_s3_class(out, "check_outliers")
  expect_length(as.logical(out), nrow(dnase1))
  h <- unname(stats::hatvalues(m))
  r <- stats::residuals(m)
  n_params <- length(stats::coef(m))
  df2 <- nrow(dnase1) - n_params
  expected <- r^2 * h / (n_params * insight::get_sigma(m)^2 * (1 - h)^2)
  expect_equal(attributes(out)$data$Distance_Cook, as.numeric(expected), tolerance = 1e-6)
  expect_equal(attributes(out)$threshold$cook, stats::qf(0.5, n_params, df2), tolerance = 1e-6)
  expect_s3_class(check_outliers(m, method = "zscore"), "check_outliers")
})

test_that("check_predictions() works for nls (#327)", {
  set.seed(1)
  out <- check_predictions(m, iterations = 10)
  expect_s3_class(out, "performance_pp_check")
  expect_identical(ncol(out), 11L)
  expect_identical(nrow(out), nrow(dnase1))
  expect_equal(out$y, dnase1$density)
})
