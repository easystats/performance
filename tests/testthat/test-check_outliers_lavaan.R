skip_on_cran()
skip_if_not_installed("lavaan")
skip_if_not_installed("semfindr")

test_that("check_outliers() computes Cook's distance for lavaan models", {
  hs <- lavaan::HolzingerSwineford1939[1:40, c("x1", "x2", "x3", "x4")]
  syntax <- "f =~ x1 + x2 + x3 + x4"
  fit <- lavaan::cfa(syntax, data = hs)

  had_tcltk <- "tcltk" %in% loadedNamespaces()
  out <- check_outliers(fit)
  expect_s3_class(out, "check_outliers")
  expect_length(out, nrow(hs))

  dat <- attributes(out)$data
  expect_false(anyNA(dat$Distance_Cook))
  expect_identical(
    which(out),
    which(dat$Distance_Cook > attributes(out)$threshold$cook)
  )

  # same distances as a leave-one-out refit (Pek & MacCallum, 2011)
  expected <- vapply(seq_len(nrow(hs)), function(i) {
    refit <- lavaan::cfa(syntax, data = hs[-i, ])
    change <- lavaan::coef(fit) - lavaan::coef(refit)
    drop(change %*% solve(lavaan::vcov(refit), change))
  }, numeric(1))
  expect_equal(dat$Distance_Cook, expected, tolerance = 1e-3)
  # no progress window, which fails without a display
  expect_identical("tcltk" %in% loadedNamespaces(), had_tcltk)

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

test_that("check_outliers() for lavaan models gives NA for refits that fail", {
  d <- lavaan::HolzingerSwineford1939[1:40, ]
  # without row 1, `z` has no variance
  d$z <- c(1, rep(0, 39))
  fit <- lavaan::sem("x1 ~ z + x2", data = d)
  expect_message(check_outliers(fit), "for 1 rows")
  out <- suppressMessages(check_outliers(fit))
  distance <- attributes(out)$data$Distance_Cook
  expect_identical(which(is.na(distance)), 1L)
  expect_silent(check_outliers(fit, verbose = FALSE))
})

test_that("check_outliers() for lavaan models with sampling weights errors", {
  d <- lavaan::HolzingerSwineford1939[1:40, ]
  d$w <- rep(1:2, 20)
  fit <- lavaan::cfa("f =~ x1 + x2 + x3", data = d, sampling.weights = "w")
  expect_error(check_outliers(fit), "sampling weights")
})
