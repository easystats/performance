test_that("mmrm models are supported", {
  skip_if_not_installed("mmrm")
  suppressMessages(library(mmrm))
  fit <- mmrm::mmrm(
    FEV1 ~ RACE + SEX + ARMCD * AVISIT + us(AVISIT | USUBJID),
    data = mmrm::fev_data
  )

  # AICc, n = number of observations, k = number of covariance parameters
  out <- model_performance(fit)
  expect_true("AICc" %in% colnames(out))
  expect_equal(
    performance_aicc(fit),
    AIC(fit) + 2 * 10 * 11 / (537 - 10 - 1),
    tolerance = 1e-4
  )

  expect_true(check_convergence(fit))

  out <- check_normality(fit)
  expect_s3_class(out, "check_normality")
  expect_equal(
    as.vector(out),
    shapiro.test(residuals(fit, type = "normalized"))$p.value,
    ignore_attr = TRUE
  )

  out <- check_outliers(fit)
  expect_s3_class(out, "check_outliers")
  expect_identical(attributes(out)$method, "zscore_robust")

  skip_if_not_installed("see")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("patchwork")
  out <- check_model(fit, check = c("qq", "homogeneity"))
  expect_named(out, c("QQ", "HOMOGENEITY"))
  expect_equal(
    sort(out$QQ$y),
    sort(as.numeric(residuals(fit, type = "normalized"))),
    ignore_attr = TRUE
  )
})

test_that("geeglm models are supported", {
  skip_if_not_installed("geepack")
  data(dietox, package = "geepack")
  m <- geepack::geeglm(
    Weight ~ Time,
    id = Pig,
    data = dietox,
    family = gaussian,
    corstr = "ar1"
  )

  out <- check_normality(m)
  expect_s3_class(out, "check_normality")
  expect_equal(
    as.vector(out),
    shapiro.test(residuals(m, type = "pearson") / sqrt(m$geese$gamma[[1]]))$p.value,
    ignore_attr = TRUE
  )

  out <- check_outliers(m)
  expect_s3_class(out, "check_outliers")
  expect_identical(attributes(out)$method, "zscore_robust")

  skip_if_not_installed("see")
  skip_if_not_installed("qqplotr")
  skip_if_not_installed("patchwork")
  out <- check_model(m, check = "homogeneity")
  expect_named(out, "HOMOGENEITY")
  expect_equal(
    out$HOMOGENEITY$y,
    sqrt(abs(residuals(m, type = "pearson") / sqrt(m$geese$gamma[[1]]))),
    ignore_attr = TRUE
  )

  # non-Gaussian models keep the existing message
  data(ohio, package = "geepack")
  m2 <- geepack::geeglm(
    resp ~ age + smoke,
    id = id,
    data = ohio,
    family = binomial,
    corstr = "exch"
  )
  expect_message(check_normality(m2), "not expected to follow")
})
