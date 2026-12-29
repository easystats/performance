test_that("item_guttman matches psych for standardized items", {
  skip_if_not_installed("psych")
  # psych::guttman() works on correlations
  ref <- suppressWarnings(psych::guttman(attitude))
  out <- item_guttman(scale(attitude))
  expect_s3_class(out, "data.frame")
  expect_named(out, paste0("Lambda_", 1:6))
  expect_equal(out$Lambda_1, ref$lambda.1, tolerance = 1e-6)
  expect_equal(out$Lambda_2, ref$lambda.2, tolerance = 1e-6)
  expect_equal(out$Lambda_3, ref$lambda.3, tolerance = 1e-6)
  expect_equal(out$Lambda_4, ref$lambda.4, tolerance = 1e-6)
  expect_equal(out$Lambda_5, ref$lambda.5, tolerance = 1e-6)
  expect_equal(out$Lambda_6, ref$lambda.6, tolerance = 1e-6)
})

test_that("item_guttman lambda 3 is Cronbach's alpha", {
  x <- mtcars[, c("cyl", "gear", "carb", "hp")]
  out <- item_guttman(x, lambda4 = FALSE)
  expect_true(is.na(out$Lambda_4))
  skip_if_not_installed("psych")
  alpha <- suppressMessages(suppressWarnings(psych::alpha(x, check.keys = FALSE)$total$raw_alpha))
  expect_equal(out$Lambda_3, alpha, tolerance = 1e-6)
  expect_gte(out$Lambda_2, out$Lambda_3)
})

test_that("item_guttman handles missing values and bad input", {
  x <- attitude
  x[1, 1] <- NA
  expect_identical(
    item_guttman(x, lambda4 = FALSE),
    item_guttman(attitude[-1, ], lambda4 = FALSE)
  )
  expect_error(item_guttman(1:5), "data frame")
  expect_error(item_guttman(attitude[, 1, drop = FALSE]), "two items")
})

test_that("item_guttman lambda 2, 4 and 6 match psych::splitHalf for covariances", {
  skip_if_not_installed("psych")
  ref <- psych::splitHalf(attitude, raw = FALSE, covar = TRUE)
  out <- item_guttman(attitude)
  expect_equal(out$Lambda_2, ref$lambda2, tolerance = 1e-6)
  expect_equal(out$Lambda_4, ref$maxrb, tolerance = 1e-6)
  expect_equal(out$Lambda_6, ref$lambda6, tolerance = 1e-6)
})
