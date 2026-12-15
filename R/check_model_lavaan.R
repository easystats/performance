#' @title Check assumptions of structural equation models
#' @name check_model_lavaan
#'
#' @description Checks assumptions of structural equation models fitted with
#' *lavaan*. The checks use the observed variables and the residual
#' covariances of the model. The visual panels of [`check_model()`] for
#' regression models rely on a single vector of residuals. Such a vector does
#' not exist for latent variable models, so `check_model()` for `lavaan` models
#' returns tables and has no `plot()` method.
#'
#' @param model A `lavaan` model, as returned by [`lavaan::cfa()`],
#' [`lavaan::sem()`], or [`lavaan::lavaan()`].
#' @param check Character vector, indicating which checks should be performed.
#' Possible values are `"multivariate_normality"`, `"outliers"`, and
#' `"residuals"`. By default (`"all"`), all checks are performed.
#' @param alpha Numeric, the significance level for the critical value of the
#' squared Mahalanobis distance. Observations above the critical value of the
#' chi-squared distribution are multivariate outliers.
#' @param z_threshold Numeric, the absolute value of the standardized residual
#' covariance above which a pair of observed variables is flagged as a local
#' misfit.
#' @param show_smooth Not used. Argument of the generic.
#' @param verbose Toggle warnings and messages.
#' @param ... Currently not used.
#'
#' @section Checks:
#' - **Multivariate normality**: Mardia's tests of multivariate skewness and
#'   kurtosis of the observed variables. Maximum likelihood estimation assumes
#'   multivariate normality. Large samples reject normality for small
#'   deviations, so the statistics are more informative than the p-values.
#' - **Outliers**: Squared Mahalanobis distance of each observation to the
#'   sample mean of the observed variables, compared to the critical value of
#'   the chi-squared distribution with one degree of freedom per observed
#'   variable.
#' - **Residuals**: Standardized residual covariances from
#'   [`lavaan::lavResiduals()`] (correlation residuals according to Bentler).
#'   Absolute values above `z_threshold` indicate pairs of observed variables
#'   whose covariance the model does not reproduce.
#'
#' Models with ordered (categorical) indicators are not supported, because
#' Mahalanobis distances of ordinal data are not meaningful. Observations with
#' missing values are dropped for the first two checks.
#' Multivariate normality and outlier checks require raw observations. For
#' models fitted from sample covariances, use `check = "residuals"`.
#'
#' @return A list of class `check_model_lavaan` with the data frames
#' `MULTIVARIATE_NORMALITY`, `OUTLIERS`, and `RESIDUALS` (only for the
#' requested checks).
#'
#' @references
#' Mardia, K. V. (1970). Measures of multivariate skewness and kurtosis with
#' applications. Biometrika, 57(3), 519-530.
#'
#' @examplesIf requireNamespace("lavaan", quietly = TRUE)
#' model <- lavaan::cfa(
#'   "visual =~ x1 + x2 + x3
#'    textual =~ x4 + x5 + x6
#'    speed =~ x7 + x8 + x9",
#'   data = lavaan::HolzingerSwineford1939
#' )
#' check_model(model)
#' @export
check_model.lavaan <- function(
  model = NULL,
  check = "all",
  alpha = 0.001,
  z_threshold = 1.96,
  show_smooth = TRUE,
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("lavaan")

  all_checks <- c("multivariate_normality", "outliers", "residuals")
  if (identical(check, "all")) {
    check <- all_checks
  }
  check <- match.arg(check, all_checks, several.ok = TRUE)

  if (length(lavaan::lavInspect(model, "ordered")) > 0) {
    insight::format_error(
      "`check_model()` does not support `lavaan` models with ordered indicators."
    )
  }

  group_names <- lavaan::lavInspect(model, "group.label")
  n_groups <- lavaan::lavInspect(model, "ngroups")
  if (length(group_names) != n_groups) {
    group_names <- as.character(seq_len(n_groups))
  }

  out <- list()

  if (any(c("multivariate_normality", "outliers") %in% check)) {
    case_idx <- lavaan::lavInspect(model, "case.idx")
    if (!is.list(case_idx)) {
      case_idx <- list(case_idx)
    }
    if (!any(lengths(case_idx))) {
      insight::format_error(
        "Raw observations are required for multivariate normality and outlier checks.",
        "For models fitted from sample covariances, use `check = \"residuals\"`."
      )
    }

    group_data <- lavaan::lavInspect(model, "data")
    if (!is.list(group_data)) {
      group_data <- list(group_data)
    }
    names(group_data) <- group_names

    complete <- Map(
      function(x, idx) {
        keep <- stats::complete.cases(x)
        list(x = x[keep, , drop = FALSE], idx = idx[keep])
      },
      group_data,
      case_idx
    )
    if (verbose && any(vapply(group_data, anyNA, logical(1)))) {
      insight::format_alert(
        "Observations with missing values are dropped to compute multivariate normality and outliers."
      )
    }
    if ("multivariate_normality" %in% check) {
      out$MULTIVARIATE_NORMALITY <- .rbind_groups(
        lapply(complete, function(i) .mardia_tests(i$x)),
        group_names
      )
    }
    if ("outliers" %in% check) {
      out$OUTLIERS <- .rbind_groups(
        lapply(complete, function(i) .mahalanobis_outliers(i$x, i$idx, alpha)),
        group_names
      )
    }
  }

  if ("residuals" %in% check) {
    out$RESIDUALS <- .lavaan_residual_covariances(model, group_names, z_threshold)
  }

  class(out) <- c("check_model_lavaan", "list")
  attr(out, "alpha") <- alpha
  attr(out, "z_threshold") <- z_threshold
  out
}


# Mardia's multivariate skewness and kurtosis. The n x n matrix of cross
# products is processed in blocks of rows.
.mardia_tests <- function(x, block_size = 500) {
  n <- nrow(x)
  p <- ncol(x)
  x_centered <- sweep(x, 2, colMeans(x))
  precision <- solve(crossprod(x_centered) / n)
  left <- x_centered %*% precision
  skew_sum <- 0
  for (start in seq(1, n, by = block_size)) {
    rows <- start:min(start + block_size - 1, n)
    skew_sum <- skew_sum + sum((left[rows, , drop = FALSE] %*% t(x_centered))^3)
  }
  kurt <- sum(rowSums(left * x_centered)^2) / n

  skew_stat <- skew_sum / n^2 * n / 6
  skew_df <- p * (p + 1) * (p + 2) / 6
  kurt_stat <- (kurt - p * (p + 2)) / sqrt(8 * p * (p + 2) / n)

  data.frame(
    Test = c("Mardia skewness", "Mardia kurtosis"),
    Statistic = c(skew_stat, kurt_stat),
    df = c(skew_df, NA_real_),
    p = c(
      stats::pchisq(skew_stat, skew_df, lower.tail = FALSE),
      2 * stats::pnorm(-abs(kurt_stat))
    ),
    stringsAsFactors = FALSE
  )
}


.mahalanobis_outliers <- function(x, idx, alpha) {
  d2 <- stats::mahalanobis(x, colMeans(x), stats::cov(x))
  critical <- stats::qchisq(1 - alpha, df = ncol(x))
  data.frame(
    Obs = idx,
    Distance_Mahalanobis = d2,
    Critical_Value = critical,
    Outlier = d2 > critical,
    stringsAsFactors = FALSE
  )
}


.lavaan_residual_covariances <- function(model, group_names, z_threshold) {
  res <- lavaan::lavResiduals(model, type = "cor.bentler", zstat = TRUE, summary = FALSE)
  if (!is.null(res$cov.z)) {
    res <- list(res)
  }
  out <- lapply(res, function(r) {
    pairs <- which(lower.tri(r$cov.z), arr.ind = TRUE)
    data.frame(
      Variable1 = rownames(r$cov.z)[pairs[, 1]],
      Variable2 = colnames(r$cov.z)[pairs[, 2]],
      Residual = r$cov[pairs],
      z = r$cov.z[pairs],
      Large = abs(r$cov.z[pairs]) > z_threshold,
      stringsAsFactors = FALSE
    )
  })
  .rbind_groups(out, group_names)
}


# row-bind data frames of several groups and add a group column, if there is
# more than one group
.rbind_groups <- function(x, group_names) {
  if (length(x) == 1L) {
    out <- x[[1]]
  } else {
    out <- do.call(rbind, Map(function(i, g) cbind(Group = g, i), x, group_names))
  }
  row.names(out) <- NULL
  out
}


# methods ----------------------------------

#' @export
print.check_model_lavaan <- function(x, digits = 3, ...) {
  if (!is.null(x$MULTIVARIATE_NORMALITY)) {
    cat(insight::export_table(
      insight::format_table(x$MULTIVARIATE_NORMALITY, digits = digits),
      caption = c("# Multivariate normality", "blue")
    ))
    cat("\n")
  }

  if (!is.null(x$OUTLIERS)) {
    n_outliers <- sum(x$OUTLIERS$Outlier)
    alpha <- attr(x, "alpha")
    if (n_outliers == 0) {
      cat(insight::export_table(
        data.frame(Message = "No observation exceeds the critical value."),
        caption = c("# Multivariate outliers (Mahalanobis distance)", "blue")
      ))
      insight::print_color(sprintf("OK: alpha = %s.\n", alpha), "green")
    } else {
      cat(insight::export_table(
        insight::format_table(x$OUTLIERS[x$OUTLIERS$Outlier, , drop = FALSE], digits = digits),
        caption = c("# Multivariate outliers (Mahalanobis distance)", "blue")
      ))
      insight::print_color(
        sprintf(
          "Warning: %i of %i observations exceed the critical value (alpha = %s).\n",
          n_outliers,
          nrow(x$OUTLIERS),
          alpha
        ),
        "red"
      )
    }
    cat("\n")
  }

  if (!is.null(x$RESIDUALS)) {
    z_threshold <- attr(x, "z_threshold")
    large <- x$RESIDUALS[x$RESIDUALS$Large, , drop = FALSE]
    large <- large[order(-abs(large$z)), , drop = FALSE]
    if (nrow(large) == 0) {
      cat(insight::export_table(
        data.frame(Message = "No standardized residual covariance is large."),
        caption = c("# Standardized residual covariances", "blue")
      ))
      insight::print_color(sprintf("OK: absolute z below %s.\n", z_threshold), "green")
    } else {
      cat(insight::export_table(
        insight::format_table(large, digits = digits),
        caption = c("# Standardized residual covariances", "blue")
      ))
      insight::print_color(
        sprintf(
          "Warning: %i of %i residual covariances exceed an absolute z of %s.\n",
          nrow(large),
          nrow(x$RESIDUALS),
          z_threshold
        ),
        "red"
      )
    }
  }
  invisible(x)
}
