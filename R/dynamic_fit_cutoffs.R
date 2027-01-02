#' Dynamic fit index cutoffs for structural equation models
#'
#' Compute simulation-based cutoffs for the fit indices CFI, RMSEA (and its
#' upper confidence limit) and SRMR of a **lavaan** model. The cutoffs are
#' tailored to the model, the sample size, the missing data pattern and the
#' response scale of the observed data. The function implements the direct
#' discrepancy dynamic fit index method of McNeish and Wolf (2024).
#'
#' @param model A **lavaan** model fitted to a single group. Models fitted to
#'   raw data or to a covariance matrix (`sample.cov` and `sample.nobs`) are
#'   supported. Models with ordered indicators need raw data.
#' @param mad Numeric vector of target mean absolute discrepancies (MAD), see
#'   section 'Method'. The defaults `0.038`, `0.05` and `0.06` are labeled
#'   "close", "fair" and "mediocre" in the output. The correctly specified model
#'   (`MAD = 0`) is always simulated, and a `0` in `mad` is ignored.
#' @param iterations Number of simulated data sets per MAD level (and for the
#'   correctly specified model).
#' @param verbose Toggle the progress message and the warning that summarizes
#'   failed replications. Warnings from individual refits are suppressed.
#' @param ... Currently ignored.
#'
#' @return A data frame of class `performance_dynamic_fit` in long format with
#'   one row per fit index and MAD level and the columns:
#'
#'   - `Index`: `"CFI"`, `"RMSEA"`, `"RMSEA_CI_high"` or `"SRMR"`.
#'   - `MAD`: the target MAD (`0` for the correctly specified model).
#'   - `MAD_simulated`: the mean MAD of the simulated misspecified correlation
#'     matrices.
#'   - `Cutoff`: the cutoff.
#'   - `Sensitivity`: the share of misspecified models that the cutoff rejects.
#'     It is `NA` for `MAD = 0`.
#'   - `Specificity`: the share of correctly specified models that the cutoff
#'     does not reject.
#'
#'   The attributes `fit_indices` (the fit indices of `model`), `iterations`,
#'   `n`, `n_failed` and `eta` (both per MAD level) and `labels` hold further
#'   information.
#'
#' @section Method:
#' The function follows these steps (McNeish and Wolf, 2024, Appendix A).
#'
#' 1. It takes the correlation matrix implied by the fitted model.
#' 2. It simulates `iterations` data sets from this matrix. The data have the
#'    sample size and the missing value pattern of the original data. Ordered
#'    indicators are cut at the marginal thresholds of the original data.
#'    Continuous indicators get the model-implied means and standard
#'    deviations. McNeish and Wolf (2024) simulate standardized data, which
#'    gives the same fit indices for models without constraints on
#'    unstandardized parameters. With such constraints (e.g., equal loadings),
#'    only data on the scale of the model are consistent with the model.
#' 3. For each target MAD, it simulates `iterations` data sets from
#'    misspecified correlation matrices (see below).
#' 4. It refits the model to every simulated data set, with the same options
#'    as the original fit (estimator, missing data handling, constraints), and
#'    stores the fit indices. (Co)variances of exogenous covariates that
#'    **lavaan** fixes to the sample values are taken from each simulated data
#'    set.
#' 5. For each index and MAD level, it compares the indices from the
#'    misspecified and the correctly specified models.
#'
#' The MAD is the mean absolute off-diagonal element of the discrepancy matrix
#' between the data-generating correlation matrix and the correlation matrix
#' implied by the model. A misspecified correlation matrix is generated from
#' the Cholesky root of the model-implied matrix plus the Cholesky root of a
#' random correlation matrix with Lewandowski-Kurowicka-Joe (LKJ) distribution
#' (Lewandowski et al., 2009). The LKJ parameter `eta` controls the size of the
#' discrepancy. The function derives `eta` from the target MAD in closed form,
#' because each off-diagonal element `r` of an LKJ matrix with `p` variables
#' has `(r + 1) / 2 ~ Beta(a, a)` with `a = eta - 1 + p / 2`. McNeish and Wolf
#' (2024) use a simulated look-up table instead.
#'
#' The target MAD applies to the random correlation matrix. The achieved MAD
#' of the discrepancy matrix (`MAD_simulated`) can be smaller than the target,
#' in particular for highly correlated indicators. Report it next to the target
#' MAD.
#'
#' The discrepancy matrix covers all observed variables. Discrepancies among
#' exogenous covariates cause no misfit, because the model does not restrict
#' their (co)variances. Models with many covariates and few degrees of freedom
#' thus have a low sensitivity.
#'
#' @section Interpretation:
#' A cutoff rejects 95% of the simulated models at the given target MAD
#' (sensitivity) and at most 5% of the correctly specified models
#' (specificity). A fit index that passes the cutoff does not indicate a
#' misspecification at this MAD level. For some models, no value achieves both
#' rates. Then, the cutoff keeps a specificity of 95%, and the lower
#' sensitivity is reported.
#'
#' The default MAD values `0.038`, `0.05` and `0.06` reproduce the RMSEA
#' benchmarks of Hu and Bentler (1999; .06), Browne and Cudeck (1993; .08) and
#' MacCallum et al. (1996; .10) for the population model of Hu and Bentler
#' (1999) with 500 observations (McNeish and Wolf, 2024).
#'
#' @section Runtime and reproducibility:
#' The function fits `iterations * (1 + length(mad))` models. Use a small
#' `iterations` value to test a model, and the default or more for reporting.
#' The simulation uses the random number generator, so call [set.seed()] before
#' the function for reproducible results. The cutoffs vary with the simulation
#' error, which decreases with `iterations`. Replications that error or do not
#' converge are excluded and counted in the `n_failed` attribute.
#'
#' @section Limitations:
#' - Only single-group models are supported.
#' - Continuous indicators are simulated from a multivariate normal
#'   distribution. The method does not reproduce non-normality of continuous
#'   data.
#' - The indices are the standard (not the scaled or robust) CFI, RMSEA, RMSEA
#'   upper confidence limit and SRMR from [`model_performance()`][model_performance.lavaan].
#' - Install `clusterGeneration` before calling this function.
#'
#' @references
#'
#' - McNeish, D., and Wolf, M. G. (2024). Direct discrepancy dynamic fit index
#'   cutoffs for arbitrary covariance structure models. Structural Equation
#'   Modeling, 31(5), 835-862. \doi{10.1080/10705511.2024.2308005}
#'
#' - McNeish, D., and Wolf, M. G. (2023). Dynamic fit index cutoffs for
#'   confirmatory factor analysis models. Psychological Methods, 28(1),
#'   61-88. \doi{10.1037/met0000425}
#'
#' - Lewandowski, D., Kurowicka, D., and Joe, H. (2009). Generating random
#'   correlation matrices based on vines and extended onion method. Journal of
#'   Multivariate Analysis, 100(9), 1989-2001. \doi{10.1016/j.jmva.2009.04.008}
#'
#' - Hu, L., and Bentler, P. M. (1999). Cutoff criteria for fit indexes in
#'   covariance structure analysis: Conventional criteria versus new
#'   alternatives. Structural Equation Modeling, 6(1), 1-55.
#'
#' - Browne, M. W., and Cudeck, R. (1993). Alternative ways of assessing model
#'   fit. In K. A. Bollen and J. S. Long (Eds.), Testing structural equation
#'   models (pp. 136-162). Sage.
#'
#' - MacCallum, R. C., Browne, M. W., and Sugawara, H. M. (1996). Power
#'   analysis and determination of sample size for covariance structure
#'   modeling. Psychological Methods, 1(2), 130-149.
#'
#' @examplesIf require("lavaan") && require("clusterGeneration") && identical(Sys.getenv("NOT_CRAN"), "true")
#' data(HolzingerSwineford1939, package = "lavaan")
#' structure <- " visual  =~ x1 + x2 + x3
#'                textual =~ x4 + x5 + x6
#'                speed   =~ x7 + x8 + x9 "
#' model <- lavaan::cfa(structure, data = HolzingerSwineford1939)
#' set.seed(123)
#' # use at least 500 iterations for reporting
#' dynamic_fit_cutoffs(model, iterations = 20)
#' @export
dynamic_fit_cutoffs <- function(
  model,
  mad = c(0.038, 0.05, 0.06),
  iterations = 500,
  verbose = TRUE,
  ...
) {
  UseMethod("dynamic_fit_cutoffs")
}


#' @export
dynamic_fit_cutoffs.default <- function(model, ...) {
  insight::format_error(
    "`dynamic_fit_cutoffs()` is only available for models of class `lavaan`."
  )
}


#' @export
dynamic_fit_cutoffs.lavaan <- function(
  model,
  mad = c(0.038, 0.05, 0.06),
  iterations = 500,
  verbose = TRUE,
  ...
) {
  insight::check_if_installed(c("lavaan", "clusterGeneration"))

  # checks ----------------------------------------------------------------

  if (lavaan::lavInspect(model, "ngroups") != 1) {
    insight::format_error(
      "`dynamic_fit_cutoffs()` is not yet supported for multiple-group models."
    )
  }
  if (!isTRUE(lavaan::lavInspect(model, "converged"))) {
    insight::format_error("The model did not converge.")
  }
  .dfi_check_arguments(mad, iterations)
  iterations <- as.integer(iterations)
  mad <- sort(unique(mad[mad > 0]))
  default_mad <- c(0.038, 0.05, 0.06)

  # model-implied correlation matrix and data characteristics -----------------

  P_hat <- stats::cov2cor(lavaan::lavInspect(model, "cov.ov"))
  p <- ncol(P_hat)
  vars <- colnames(P_hat)
  if (p < 3) {
    insight::format_error("The model needs at least 3 observed variables.")
  }
  chol_P <- tryCatch(chol(P_hat), error = function(e) NULL)
  if (is.null(chol_P)) {
    insight::format_error(
      "The model-implied correlation matrix is not positive definite."
    )
  }

  # one eta per MAD level (errors for infeasible MAD values)
  eta <- vapply(mad, .lkj_eta, numeric(1), p = p)

  chars <- .dfi_data_characteristics(model, vars)
  n <- chars$n

  # simulation ------------------------------------------------------------

  if (verbose) {
    insight::format_alert(sprintf(
      "Fitting %d models (%d iterations for each of %d MAD levels). This can take a while.",
      iterations * (1 + length(mad)),
      iterations,
      1 + length(mad)
    ))
  }

  sim <- function(draw_matrix) {
    results <- lapply(seq_len(iterations), function(i) {
      mad_simulated <- NA_real_
      tryCatch(
        {
          corr <- draw_matrix()
          mad_simulated <- attr(corr, "mad")
          fit <- .dfi_refit(model, .dfi_simulate_data(corr, chars))
          c(mad_simulated, fit)
        },
        error = function(e) c(mad_simulated, rep(NA_real_, 4))
      )
    })
    results <- do.call(rbind, results)
    colnames(results) <- c("MAD_simulated", "CFI", "RMSEA", "RMSEA_CI_high", "SRMR")
    results
  }

  sims <- list(sim(function() structure(P_hat, mad = 0)))
  for (i in seq_along(mad)) {
    sims[[i + 1]] <- sim(function() .dfi_misspecified_matrix(P_hat, eta[i]))
  }
  names(sims) <- c("0", as.character(mad))

  # failed replications are those without all four finite indices
  valid <- lapply(sims, function(i) stats::complete.cases(i) & is.finite(rowSums(i)))
  n_failed <- vapply(valid, function(i) sum(!i), numeric(1))
  if (any(vapply(valid, sum, numeric(1)) < 2)) {
    insight::format_error(
      "Fewer than 2 replications converged. Check the model or increase `iterations`."
    )
  }
  if (verbose && any(n_failed > 0)) {
    insight::format_warning(sprintf(
      "%d of %d replications failed or did not converge and were excluded.",
      sum(n_failed),
      length(sims) * iterations
    ))
  }
  sims <- Map(function(s, v) s[v, , drop = FALSE], sims, valid)

  # cutoffs ---------------------------------------------------------------

  indices <- c("CFI", "RMSEA", "RMSEA_CI_high", "SRMR")
  out <- .dfi_cutoff_table(sims, mad, indices)

  own <- suppressWarnings(
    lavaan::fitMeasures(model, c("cfi", "rmsea", "rmsea.ci.upper", "srmr"))
  )
  attr(out, "fit_indices") <- stats::setNames(as.numeric(own), indices)
  attr(out, "iterations") <- iterations
  attr(out, "n") <- n
  attr(out, "n_failed") <- stats::setNames(n_failed, c(0, mad))
  attr(out, "eta") <- stats::setNames(eta, mad)
  if (identical(mad, default_mad)) {
    attr(out, "labels") <- stats::setNames(c("close", "fair", "mediocre"), mad)
  }
  class(out) <- c("performance_dynamic_fit", "data.frame")
  out
}


# long table of cutoffs, one row per index and MAD level
.dfi_cutoff_table <- function(sims, mad, indices) {
  out <- lapply(indices, function(index) {
    correct <- sims[[1]][, index]
    cutoff <- unname(stats::quantile(
      correct,
      probs = if (index == "CFI") 0.05 else 0.95,
      type = 7
    ))
    rows <- list(data.frame(
      Index = index,
      MAD = 0,
      MAD_simulated = 0,
      Cutoff = cutoff,
      Sensitivity = NA_real_,
      Specificity = if (index == "CFI") {
        mean(correct >= cutoff)
      } else {
        mean(correct <= cutoff)
      },
      stringsAsFactors = FALSE
    ))
    for (i in seq_along(mad)) {
      misspecified <- sims[[i + 1]]
      res <- .dfi_cutoff(
        correct,
        misspecified[, index],
        higher_is_better = index == "CFI"
      )
      rows[[i + 1]] <- data.frame(
        Index = index,
        MAD = mad[i],
        MAD_simulated = mean(misspecified[, "MAD_simulated"]),
        Cutoff = res$cutoff,
        Sensitivity = res$sensitivity,
        Specificity = res$specificity,
        stringsAsFactors = FALSE
      )
    }
    do.call(rbind, rows)
  })
  out <- do.call(rbind, out)
  rownames(out) <- NULL
  out
}


.dfi_check_arguments <- function(mad, iterations) {
  if (
    !is.numeric(iterations) ||
      length(iterations) != 1 ||
      is.na(iterations) ||
      iterations < 2
  ) {
    insight::format_error("`iterations` must be a single number of at least 2.")
  }
  if (!is.numeric(mad) || anyNA(mad) || any(mad < 0)) {
    insight::format_error("`mad` must be a numeric vector of non-negative values.")
  }
  if (!any(mad > 0)) {
    insight::format_error("`mad` must contain at least one value larger than 0.")
  }
}


# print -------------------------------------------------------------------

#' @export
print.performance_dynamic_fit <- function(x, digits = 3, ...) {
  insight::print_color("# Dynamic fit index cutoffs (direct discrepancy)\n\n", "blue")

  mad_labels <- attr(x, "labels")
  levels_mad <- sort(unique(x$MAD))
  row_label <- function(m) {
    if (m == 0) {
      "0 (correct model)"
    } else if (is.null(mad_labels)) {
      format(m)
    } else {
      sprintf("%s (%s)", format(m), mad_labels[[as.character(m)]])
    }
  }

  wide <- function(column) {
    out <- data.frame(MAD = vapply(levels_mad, row_label, character(1)))
    for (index in unique(x$Index)) {
      rows <- x[x$Index == index, ]
      out[[index]] <- rows[[column]][match(levels_mad, rows$MAD)]
    }
    out
  }

  cutoffs <- wide("Cutoff")
  cutoffs <- cbind(
    cutoffs[1],
    `MAD (simulated)` = vapply(
      levels_mad,
      function(m) mean(x$MAD_simulated[x$MAD == m]),
      numeric(1)
    ),
    cutoffs[-1]
  )
  cat(insight::export_table(cutoffs, digits = digits, caption = "Cutoffs"))

  sens <- wide("Sensitivity")[levels_mad > 0, , drop = FALSE]
  cat("
")
  cat(insight::export_table(
    sens,
    digits = digits,
    caption = "Sensitivity (share of misspecified models rejected)"
  ))

  # the model's own values
  own <- attr(x, "fit_indices")
  cat("\n")
  for (index in names(own)) {
    rows <- x[x$Index == index & x$MAD > 0, ]
    meets <- if (index == "CFI") own[[index]] >= rows$Cutoff else own[[index]] <= rows$Cutoff
    verdict <- if (any(meets, na.rm = TRUE)) {
      sprintf("meets the cutoff for MAD = %s", row_label(rows$MAD[which(meets)[1]]))
    } else {
      "meets no cutoff"
    }
    cat(sprintf("%s = %s %s\n", index, format(round(own[[index]], digits)), verdict))
  }

  n_failed <- attr(x, "n_failed")
  cat(sprintf(
    "\n%d iterations per MAD level, n = %d.",
    attr(x, "iterations"),
    attr(x, "n")
  ))
  if (sum(n_failed) > 0) {
    cat(sprintf(" %d failed replications were excluded.", sum(n_failed)))
  }
  cat("\n")
  invisible(x)
}


# helpers -----------------------------------------------------------------

# mean absolute off-diagonal value of a p x p LKJ(eta) correlation matrix
.lkj_mad <- function(eta, p) {
  a <- eta - 1 + p / 2
  exp(lgamma(a + 0.5) - lgamma(a + 1)) / sqrt(pi)
}


# inverse of .lkj_mad()
.lkj_eta <- function(mad, p) {
  lower <- 1e-8
  upper <- 1e8
  max_mad <- .lkj_mad(lower, p)
  if (mad >= max_mad) {
    insight::format_error(sprintf(
      "`mad` values must be below %s for a model with %d observed variables (MAD = %s is not feasible).",
      format(round(max_mad, 3)),
      p,
      format(mad)
    ))
  }
  if (mad <= .lkj_mad(upper, p)) {
    insight::format_error(sprintf("MAD = %s is too small.", format(mad)))
  }
  exp(stats::uniroot(
    function(log_eta) .lkj_mad(exp(log_eta), p) - mad,
    interval = log(c(lower, upper)),
    tol = 1e-10
  )$root)
}


# one misspecified data generation correlation matrix (McNeish & Wolf, 2024)
.dfi_misspecified_matrix <- function(P_hat, eta) {
  p <- ncol(P_hat)
  disc <- clusterGeneration::rcorrmatrix(p, alphad = eta)
  chol_sum <- t(chol(P_hat)) + t(chol(disc)) - diag(p)
  P_miss <- stats::cov2cor(tcrossprod(chol_sum))
  dimnames(P_miss) <- dimnames(P_hat)
  structure(
    P_miss,
    mad = mean(abs((P_miss - P_hat)[lower.tri(P_hat)]))
  )
}


# n, missing value mask, and thresholds of the original data
.dfi_data_characteristics <- function(model, vars) {
  raw_data <- tryCatch(lavaan::lavInspect(model, "data"), error = function(e) NULL)
  has_raw <- is.matrix(raw_data) && nrow(raw_data) > 0 && ncol(raw_data) > 0
  ordered_vars <- intersect(vars, lavaan::lavNames(model, "ov.ord"))

  if (!has_raw) {
    if (length(ordered_vars)) {
      insight::format_error(
        "Models with ordered indicators need to be fitted to raw data."
      )
    }
    return(.dfi_scale(model, vars, list(
      n = as.integer(lavaan::lavInspect(model, "nobs")),
      vars = vars,
      na = NULL,
      thresholds = list()
    )))
  }

  if (!is.null(colnames(raw_data))) {
    raw_data <- raw_data[, vars, drop = FALSE]
  }
  thresholds <- lapply(stats::setNames(ordered_vars, ordered_vars), function(v) {
    prop <- table(raw_data[, v]) / sum(!is.na(raw_data[, v]))
    list(
      levels = as.numeric(names(prop)),
      cut = stats::qnorm(cumsum(as.numeric(prop)))[-length(prop)]
    )
  })
  .dfi_scale(model, vars, list(
    n = nrow(raw_data),
    vars = vars,
    na = if (anyNA(raw_data)) is.na(raw_data),
    thresholds = thresholds
  ))
}


# add the model-implied means and standard deviations of the continuous
# variables to the data characteristics. Ordered variables stay standardized.
.dfi_scale <- function(model, vars, chars) {
  implied_means <- lavaan::lavInspect(model, "mean.ov")
  chars$sd <- sqrt(diag(lavaan::lavInspect(model, "cov.ov")))[vars]
  chars$mean <- if (length(implied_means)) {
    implied_means[vars]
  } else {
    stats::setNames(rep(0, length(vars)), vars)
  }
  chars$sd[names(chars$thresholds)] <- 1
  chars$mean[names(chars$thresholds)] <- 0
  chars
}


# simulate one data set from correlation matrix `corr`
.dfi_simulate_data <- function(corr, chars) {
  p <- ncol(corr)
  X <- matrix(stats::rnorm(chars$n * p), chars$n, p) %*% chol(corr)
  X <- X * rep(chars$sd, each = chars$n) + rep(chars$mean, each = chars$n)
  colnames(X) <- chars$vars
  if (!is.null(chars$na)) {
    X[chars$na] <- NA
  }
  X <- as.data.frame(X)
  for (v in names(chars$thresholds)) {
    th <- chars$thresholds[[v]]
    X[[v]] <- factor(
      th$levels[findInterval(X[[v]], th$cut) + 1],
      levels = th$levels,
      ordered = TRUE
    )
  }
  X
}


# refit the model to new data, returns the four fit indices, or NA if the fit failed
.dfi_refit <- function(model, data) {
  # lavaan() restores the random number generator state on exit. Evaluate a
  # lazy `data` argument here, so that each replication draws new data.
  force(data)
  tryCatch(
    suppressWarnings({
      opts <- model@Options
      # standard errors are not needed for the four indices
      opts$se <- "none"
      # with `fixed.x = TRUE`, the parameter table holds the (co)variances of
      # exogenous covariates from the original data. Remove these values, so
      # that lavaan takes them from the new data.
      partable <- model@ParTable
      exo <- partable$exo == 1
      partable$ustart[exo] <- NA
      partable$est[exo] <- NA
      partable$start[exo] <- NA
      fit <- lavaan::lavaan(
        slotOptions = opts,
        slotParTable = partable,
        data = data
      )
      if (lavaan::lavInspect(fit, "converged")) {
        as.numeric(
          lavaan::fitMeasures(fit, c("cfi", "rmsea", "rmsea.ci.upper", "srmr"))
        )
      } else {
        rep(NA_real_, 4)
      }
    }),
    error = function(e) rep(NA_real_, 4)
  )
}


# Cutoff, sensitivity and specificity for one fit index (McNeish & Wolf, 2024,
# step B6). `correct` and `miss` are the index values of the correctly and the
# incorrectly specified models.
.dfi_cutoff <- function(correct, miss, higher_is_better = FALSE) {
  if (higher_is_better) {
    q_miss <- unname(stats::quantile(miss, 0.95, type = 7))
    q_correct <- unname(stats::quantile(correct, 0.05, type = 7))
    both_possible <- q_miss <= q_correct
    cutoff <- if (both_possible) q_miss else q_correct
    sensitivity <- mean(miss < cutoff)
    specificity <- mean(correct >= cutoff)
  } else {
    q_miss <- unname(stats::quantile(miss, 0.05, type = 7))
    q_correct <- unname(stats::quantile(correct, 0.95, type = 7))
    both_possible <- q_miss >= q_correct
    cutoff <- if (both_possible) q_miss else q_correct
    sensitivity <- mean(miss > cutoff)
    specificity <- mean(correct <= cutoff)
  }
  list(cutoff = cutoff, sensitivity = sensitivity, specificity = specificity)
}
