skip_if_not_installed("lavaan")

cfa_model <- function(data = lavaan::HolzingerSwineford1939, ...) {
  lavaan::cfa(
    "visual =~ x1 + x2 + x3
     textual =~ x4 + x5 + x6
     speed =~ x7 + x8 + x9",
    data = data,
    ...
  )
}

test_that("check_model() for lavaan models returns the requested checks", {
  m <- cfa_model()
  out <- check_model(m)
  expect_s3_class(out, "check_model_lavaan")
  expect_named(out, c("MULTIVARIATE_NORMALITY", "OUTLIERS", "RESIDUALS"))
  expect_named(
    check_model(m, check = c("outliers", "residuals")),
    c("OUTLIERS", "RESIDUALS")
  )
  expect_error(check_model(m, check = "linearity"), "should be one of")
  expect_output(print(out), "Multivariate normality")
  expect_output(print(out), "Standardized residual covariances")
})

test_that("check_model() for lavaan models: Mardia's tests", {
  m <- cfa_model()
  x <- as.matrix(lavaan::HolzingerSwineford1939[, paste0("x", 1:9)])
  n <- nrow(x)
  p <- ncol(x)
  # direct implementation of Mardia (1970) with the maximum likelihood covariance
  xc <- sweep(x, 2, colMeans(x))
  s_inv <- solve(crossprod(xc) / n)
  g <- xc %*% s_inv %*% t(xc)
  b1 <- sum(g^3) / n^2
  b2 <- sum(diag(g)^2) / n

  out <- check_model(m, check = "multivariate_normality")$MULTIVARIATE_NORMALITY
  expect_equal(out$Statistic[1], n * b1 / 6, tolerance = 1e-8)
  expect_equal(out$df[1], p * (p + 1) * (p + 2) / 6)
  expect_equal(
    out$Statistic[2],
    (b2 - p * (p + 2)) / sqrt(8 * p * (p + 2) / n),
    tolerance = 1e-8
  )

  # block-wise computation does not change the result
  expect_equal(
    performance:::.mardia_tests(x, block_size = 7),
    performance:::.mardia_tests(x, block_size = 500)
  )
})

test_that("check_model() for lavaan models: outliers and residuals", {
  m <- cfa_model()
  out <- check_model(m)
  x <- as.matrix(lavaan::HolzingerSwineford1939[, paste0("x", 1:9)])
  d2 <- stats::mahalanobis(x, colMeans(x), stats::cov(x))
  expect_equal(out$OUTLIERS$Distance_Mahalanobis, unname(d2), tolerance = 1e-8)
  expect_identical(sum(out$OUTLIERS$Outlier), sum(d2 > stats::qchisq(0.999, 9)))
  expect_identical(
    sum(check_model(m, alpha = 0.05)$OUTLIERS$Outlier),
    sum(d2 > stats::qchisq(0.95, 9))
  )

  res <- lavaan::lavResiduals(m, type = "cor.bentler", zstat = TRUE, summary = FALSE)
  expect_identical(nrow(out$RESIDUALS), 36L)
  expect_equal(
    out$RESIDUALS$z[out$RESIDUALS$Variable1 == "x8" & out$RESIDUALS$Variable2 == "x7"],
    unname(res$cov.z["x8", "x7"]),
    tolerance = 1e-8
  )
  expect_identical(out$RESIDUALS$Large, abs(out$RESIDUALS$z) > 1.96)
})

test_that("check_model() for lavaan models: groups, missing data, ordered data", {
  m <- lavaan::cfa(
    "visual =~ x1 + x2 + x3 + x4",
    data = lavaan::HolzingerSwineford1939,
    group = "school"
  )
  out <- check_model(m)
  expect_identical(
    unique(out$MULTIVARIATE_NORMALITY$Group),
    c("Pasteur", "Grant-White")
  )
  expect_identical(nrow(out$OUTLIERS), 301L)

  d <- lavaan::HolzingerSwineford1939
  d$x2[c(3, 10)] <- NA
  m <- cfa_model(d, missing = "fiml")
  expect_message(out <- check_model(m), "missing values")
  expect_identical(nrow(out$OUTLIERS), 299L)

  d <- lavaan::HolzingerSwineford1939
  d[paste0("x", 1:3)] <- lapply(d[paste0("x", 1:3)], function(i) {
    cut(i, quantile(i, c(0, 0.5, 1)), include.lowest = TRUE, ordered_result = TRUE)
  })
  m <- cfa_model(d, ordered = paste0("x", 1:3))
  expect_error(check_model(m), "does not support")
})

test_that("check_model() uses sample covariances for lavaan residuals", {
  d <- lavaan::HolzingerSwineford1939
  x <- d[, paste0("x", 1:9)]
  m <- cfa_model(NULL, sample.cov = stats::cov(x), sample.nobs = nrow(x))
  out <- check_model(m, check = "residuals")
  expect_named(out, "RESIDUALS")
  reference <- lavaan::lavResiduals(m, type = "cor.bentler", zstat = TRUE, summary = FALSE)
  expect_equal(out$RESIDUALS$z, reference$cov.z[lower.tri(reference$cov.z)])
  expect_error(check_model(m, check = "outliers"), "Raw observations")

  groups <- split(x, d$school)
  grouped <- cfa_model(
    NULL,
    sample.cov = lapply(groups, stats::cov),
    sample.nobs = vapply(groups, nrow, integer(1))
  )
  out <- check_model(grouped, check = "residuals")
  expect_identical(unique(out$RESIDUALS$Group), names(groups))
  expect_identical(nrow(out$RESIDUALS), 72L)
  expect_error(check_model(grouped, check = "multivariate_normality"), "Raw observations")
})
