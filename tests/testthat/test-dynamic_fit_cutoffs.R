test_that(".lkj_eta() inverts .lkj_mad()", {
  for (p in c(3, 9, 25)) {
    for (m in c(0.02, 0.05, 0.1)) {
      eta <- performance:::.lkj_eta(m, p)
      expect_equal(performance:::.lkj_mad(eta, p), m, tolerance = 1e-8)
    }
  }
  expect_error(performance:::.lkj_eta(0.9, 4), regex = "not feasible")
})

test_that(".lkj_mad() matches the mean |r| of LKJ draws", {
  skip_if_not_installed("clusterGeneration")
  skip_on_cran()
  set.seed(627)
  p <- 6
  eta <- 5
  draws <- replicate(2000, {
    d <- clusterGeneration::rcorrmatrix(p, alphad = eta)
    mean(abs(d[lower.tri(d)]))
  })
  se <- stats::sd(draws) / sqrt(length(draws))
  expect_lt(abs(mean(draws) - performance:::.lkj_mad(eta, p)), 4 * se)
})

test_that(".dfi_cutoff() chooses the cutoff in both directions", {
  correct <- 1:100 / 100
  q_correct <- unname(stats::quantile(correct, 0.95))

  # lower is better, distributions separate: cutoff is the 5th percentile of
  # the misspecified values
  miss <- 2 + 1:100 / 100
  res <- performance:::.dfi_cutoff(correct, miss)
  expect_equal(res$cutoff, unname(stats::quantile(miss, 0.05)), tolerance = 1e-10)
  expect_equal(res$sensitivity, 0.95)
  expect_identical(res$specificity, 1)

  # lower is better, distributions overlap: cutoff keeps 95% specificity
  miss <- 0.5 + 1:100 / 100
  res <- performance:::.dfi_cutoff(correct, miss)
  expect_equal(res$cutoff, q_correct, tolerance = 1e-10)
  expect_equal(res$sensitivity, mean(miss > q_correct), tolerance = 1e-10)
  expect_lt(res$sensitivity, 0.95)
  expect_equal(res$specificity, mean(correct <= q_correct), tolerance = 1e-10)
  expect_gte(res$specificity, 0.95)

  # higher is better, distributions separate
  miss <- -2 + 1:100 / 100
  res <- performance:::.dfi_cutoff(correct, miss, higher_is_better = TRUE)
  expect_equal(res$cutoff, unname(stats::quantile(miss, 0.95)), tolerance = 1e-10)
  expect_equal(res$sensitivity, 0.95)
  expect_identical(res$specificity, 1)

  # higher is better, distributions overlap
  miss <- -0.5 + 1:100 / 100
  q_correct <- unname(stats::quantile(correct, 0.05))
  res <- performance:::.dfi_cutoff(correct, miss, higher_is_better = TRUE)
  expect_equal(res$cutoff, q_correct, tolerance = 1e-10)
  expect_equal(res$sensitivity, mean(miss < q_correct), tolerance = 1e-10)
  expect_lt(res$sensitivity, 0.95)
  expect_equal(res$specificity, mean(correct >= q_correct), tolerance = 1e-10)
  expect_gte(res$specificity, 0.95)
})

test_that("dynamic_fit_cutoffs() errors for invalid input", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")

  expect_error(dynamic_fit_cutoffs(lm(mpg ~ wt, mtcars)), regex = "lavaan")

  data(HolzingerSwineford1939, package = "lavaan")
  structure <- "visual =~ x1 + x2 + x3
                textual =~ x4 + x5 + x6"
  m_group <- lavaan::cfa(structure, HolzingerSwineford1939, group = "school")
  expect_error(dynamic_fit_cutoffs(m_group), regex = "multiple-group")

  model <- lavaan::cfa(structure, HolzingerSwineford1939)
  expect_error(dynamic_fit_cutoffs(model, mad = 0.9, iterations = 5), regex = "not feasible")
  expect_error(dynamic_fit_cutoffs(model, mad = -0.1, iterations = 5), regex = "non-negative")
  expect_error(dynamic_fit_cutoffs(model, mad = 0, iterations = 5), regex = "larger than 0")
  expect_error(dynamic_fit_cutoffs(model, iterations = 1), regex = "iterations")
})

test_that("refits reproduce fitMeasures() on the original data", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")
  skip_on_cran()

  data(HolzingerSwineford1939, package = "lavaan")
  d <- HolzingerSwineford1939
  structure <- "visual =~ x1 + x2 + x3
                textual =~ x4 + x5 + x6
                speed =~ x7 + x8 + x9"
  vars <- paste0("x", 1:9)
  idx <- c("cfi", "rmsea", "rmsea.ci.upper", "srmr")
  refit <- function(model, data) {
    expect_equal(
      performance:::.dfi_refit(model, data),
      unname(lavaan::fitMeasures(model, idx)),
      tolerance = 1e-6
    )
  }

  # (a) ML, raw data
  refit(lavaan::cfa(structure, d), d)

  # successive replications use different data, also for lazy arguments
  m <- lavaan::cfa(structure, d)
  chars <- performance:::.dfi_data_characteristics(m, vars)
  P <- stats::cov2cor(lavaan::lavInspect(m, "cov.ov"))
  set.seed(1)
  r1 <- performance:::.dfi_refit(m, performance:::.dfi_simulate_data(P, chars))
  r2 <- performance:::.dfi_refit(m, performance:::.dfi_simulate_data(P, chars))
  expect_false(isTRUE(all.equal(r1, r2)))

  # (b) covariance matrix, refit to raw data
  m_cov <- lavaan::cfa(structure, sample.cov = stats::cov(d[vars]), sample.nobs = nrow(d))
  refit(m_cov, d)

  # (c) WLSMV with ordered indicators
  d_ord <- d
  for (v in vars) {
    d_ord[[v]] <- ordered(cut(d[[v]], stats::quantile(d[[v]], 0:4 / 4), include.lowest = TRUE, labels = FALSE))
  }
  refit(lavaan::cfa(structure, d_ord, ordered = vars, estimator = "WLSMV"), d_ord)

  # (d) FIML with missing values
  d_na <- d
  set.seed(1)
  for (v in c("x1", "x4", "x8")) {
    d_na[sample(nrow(d_na), 40), v] <- NA
  }
  refit(lavaan::cfa(structure, d_na, missing = "ml"), d_na)
})

test_that("dynamic_fit_cutoffs() returns cutoffs", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")
  skip_on_cran()

  data(HolzingerSwineford1939, package = "lavaan")
  structure <- "visual =~ x1 + x2 + x3
                textual =~ x4 + x5 + x6
                speed =~ x7 + x8 + x9"
  model <- lavaan::cfa(structure, HolzingerSwineford1939)
  set.seed(2024)
  out <- dynamic_fit_cutoffs(model, iterations = 20, verbose = FALSE)

  expect_s3_class(out, "performance_dynamic_fit")
  expect_named(out, c("Index", "MAD", "MAD_simulated", "Cutoff", "Sensitivity", "Specificity"))
  expect_shape(out, nrow = 16L)
  expect_identical(unique(out$Index), c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR"))
  expect_equal(unique(out$MAD), c(0, 0.038, 0.05, 0.06))
  expect_true(all(is.finite(out$Cutoff)))
  expect_true(all(out$Specificity >= 0.95))
  expect_true(all(is.na(out$Sensitivity[out$MAD == 0])))
  expect_true(all(out$Sensitivity[out$MAD > 0] > 0))
  expect_true(all(out$MAD_simulated[out$MAD > 0] > 0))
  expect_identical(attr(out, "iterations"), 20L)
  expect_identical(attr(out, "n"), nrow(HolzingerSwineford1939))
  expect_identical(unname(attr(out, "n_failed")), rep(0, 4))
  expect_identical(unname(attr(out, "labels")), c("close", "fair", "mediocre"))
  expect_named(attr(out, "fit_indices"), c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR"))
  expect_equal(
    unname(attr(out, "fit_indices")),
    unname(lavaan::fitMeasures(model, c("cfi", "rmsea", "rmsea.ci.upper", "srmr"))),
    tolerance = 1e-10
  )

  # misfit increases with MAD
  rmsea <- out$Cutoff[out$Index == "RMSEA"]
  expect_true(all(diff(rmsea) > 0))

  # print
  expect_output(print(out), "Dynamic fit index cutoffs")
  expect_output(print(out), "meets")
})

test_that("dynamic_fit_cutoffs() counts errors before refitting", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")

  data(HolzingerSwineford1939, package = "lavaan")
  structure <- "visual =~ x1 + x2 + x3
                textual =~ x4 + x5 + x6
                speed =~ x7 + x8 + x9"
  model <- lavaan::cfa(structure, HolzingerSwineford1939)
  draw_matrix <- performance:::.dfi_misspecified_matrix
  simulate_data <- performance:::.dfi_simulate_data
  draws <- 0L
  simulations <- 0L
  testthat::local_mocked_bindings(
    .dfi_misspecified_matrix = function(...) {
      draws <<- draws + 1L
      if (draws == 1L) {
        stop("Could not draw a correlation matrix.", call. = FALSE)
      }
      draw_matrix(...)
    },
    .dfi_simulate_data = function(...) {
      simulations <<- simulations + 1L
      if (simulations == 1L) {
        stop("Could not simulate data.", call. = FALSE)
      }
      simulate_data(...)
    },
    .package = "performance"
  )

  set.seed(2024)
  out <- dynamic_fit_cutoffs(model, mad = 0.05, iterations = 4, verbose = FALSE)
  expect_identical(attr(out, "n_failed"), c("0" = 1, "0.05" = 1))
  expect_true(all(is.finite(out$Cutoff)))
  expect_identical(draws, 4L)
  expect_identical(simulations, 7L)
})

test_that("dynamic_fit_cutoffs() supports covariance input, ordered data and missing data", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")
  skip_on_cran()

  data(HolzingerSwineford1939, package = "lavaan")
  d <- HolzingerSwineford1939
  structure <- "visual =~ x1 + x2 + x3
                textual =~ x4 + x5 + x6
                speed =~ x7 + x8 + x9"
  vars <- paste0("x", 1:9)

  # covariance input, custom MAD (no labels)
  m_cov <- lavaan::cfa(structure, sample.cov = stats::cov(d[vars]), sample.nobs = nrow(d))
  set.seed(1)
  out <- dynamic_fit_cutoffs(m_cov, mad = 0.04, iterations = 10, verbose = FALSE)
  expect_shape(out, nrow = 8L)
  expect_identical(attr(out, "n"), nrow(d))
  expect_null(attr(out, "labels"))

  # ordered indicators: simulated categories reproduce the original ones
  d_ord <- d
  for (v in vars) {
    d_ord[[v]] <- ordered(cut(d[[v]], stats::quantile(d[[v]], 0:4 / 4), include.lowest = TRUE, labels = FALSE))
  }
  m_ord <- lavaan::cfa(structure, d_ord, ordered = vars, estimator = "WLSMV")
  chars <- performance:::.dfi_data_characteristics(m_ord, vars)
  chars$n <- 20000
  set.seed(1)
  sim <- performance:::.dfi_simulate_data(stats::cov2cor(lavaan::lavInspect(m_ord, "cov.ov")), chars)
  expect_true(all(vapply(sim, is.ordered, logical(1))))
  expect_equal(
    as.numeric(table(sim$x1)) / nrow(sim),
    as.numeric(table(d_ord$x1)) / nrow(d_ord),
    tolerance = 0.02
  )
  set.seed(1)
  out <- dynamic_fit_cutoffs(m_ord, mad = 0.05, iterations = 10, verbose = FALSE)
  expect_true(all(is.finite(out$Cutoff)))

  # missing data: the missing pattern is kept
  d_na <- d
  set.seed(1)
  for (v in c("x1", "x4", "x8")) {
    d_na[sample(nrow(d_na), 40), v] <- NA
  }
  m_na <- lavaan::cfa(structure, d_na, missing = "ml")
  chars <- performance:::.dfi_data_characteristics(m_na, vars)
  sim <- performance:::.dfi_simulate_data(stats::cov2cor(lavaan::lavInspect(m_na, "cov.ov")), chars)
  expect_identical(is.na(as.matrix(sim)), is.na(as.matrix(d_na[vars])), ignore_attr = TRUE)
  out <- dynamic_fit_cutoffs(m_na, mad = 0.05, iterations = 10, verbose = FALSE)
  expect_true(all(is.finite(out$Cutoff)))
})


test_that("simulated data keep constraints on unstandardized parameters", {
  skip_if_not_installed("lavaan")
  skip_if_not_installed("clusterGeneration")
  d <- lavaan::HolzingerSwineford1939
  d$x2 <- d$x2 * 3
  # equal loadings on the unstandardized scale
  m <- lavaan::cfa(
    "visual =~ a*x1 + a*x2 + a*x3; textual =~ x4 + x5 + x6",
    data = d,
    meanstructure = TRUE
  )
  implied <- lavaan::lavInspect(m, "cov.ov")
  chars <- performance:::.dfi_data_characteristics(m, colnames(implied))
  chars$n <- 20000L
  set.seed(1)
  sim <- performance:::.dfi_simulate_data(stats::cov2cor(implied), chars)
  expect_equal(
    unname(colMeans(sim)),
    unname(lavaan::lavInspect(m, "mean.ov")[colnames(implied)]),
    tolerance = 0.02
  )
  expect_equal(unname(apply(sim, 2, stats::sd)), unname(sqrt(diag(implied))), tolerance = 0.02)
  # the correctly specified model fits the simulated data
  expect_lt(performance:::.dfi_refit(m, sim)[2], 0.01)
})


test_that(".dfi_refit() takes exogenous (co)variances from the new data", {
  skip_if_not_installed("lavaan")
  d <- stats::na.omit(lavaan::HolzingerSwineford1939)
  models <- c(
    "x1 ~ ageyr + grade\n x4 ~ x1 + ageyr",
    "f =~ x1 + x2 + x3\n f ~ ageyr + grade"
  )
  set.seed(1)
  new_data <- d[sample(nrow(d), replace = TRUE), ]
  new_data$ageyr <- 2 * new_data$ageyr
  for (syntax in models) {
    m <- lavaan::sem(syntax, data = d)
    ref <- lavaan::fitMeasures(
      lavaan::sem(syntax, data = new_data),
      c("cfi", "rmsea", "rmsea.ci.upper", "srmr")
    )
    expect_equal(performance:::.dfi_refit(m, new_data), as.numeric(ref), tolerance = 1e-5)
  }
})
