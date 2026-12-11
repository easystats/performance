#' @title Guttman's Lambda Reliability Coefficients
#' @name item_guttman
#'
#' @description Compute Guttman's lower bounds of reliability (lambda 1 to 6)
#' for a set of items or a scale. Lambda 3 equals Cronbach's alpha. The bounds
#' complement [`item_reliability()`], [`item_split_half()`] and
#' [`item_omega()`].
#'
#' @param x A data frame or matrix with items in columns.
#' @param lambda4 Logical, if `TRUE` (default), lambda 4 (the largest split-half
#' reliability) is computed with [`psych::splitHalf()`]. This requires the
#' **psych** package. If `FALSE`, lambda 4 is `NA`.
#' @param verbose Toggle warnings and messages.
#'
#' @return A data frame with one row and the columns `Lambda_1` to `Lambda_6`.
#' Higher values indicate higher reliability. `Lambda_2` is at least as large
#' as `Lambda_3` (Cronbach's alpha).
#'
#' @details
#' All coefficients are computed from the covariance matrix `C` of the items
#' (rows with missing values are removed), with `k` items and total variance
#' `V = sum(C)`.
#'
#' - Lambda 1: `1 - sum(diag(C)) / V`.
#' - Lambda 2: lambda 1 plus `sqrt(k / (k - 1) * sum(C_ij^2)) / V` for `i != j`.
#' - Lambda 3: `k / (k - 1) * lambda 1`, which is Cronbach's alpha.
#' - Lambda 4: largest split-half reliability over all splits of the items into
#'   two halves. For more than 16 items, **psych** samples the splits.
#' - Lambda 5: lambda 1 plus `2 * sqrt(max_j sum_i C_ij^2) / V` for `i != j`.
#' - Lambda 6: `1 - sum(e_j^2) / V`, where `e_j^2` is the residual variance of
#'   item `j` in the regression on all other items.
#'
#' @references
#' - Guttman, L. (1945). A basis for analyzing test-retest reliability.
#'   Psychometrika, 10(4), 255-282. \doi{10.1007/BF02288892}
#' - Revelle, W., & Zinbarg, R. E. (2009). Coefficients alpha, beta, omega, and
#'   the glb: Comments on Sijtsma. Psychometrika, 74(1), 145-154.
#'   \doi{10.1007/s11336-008-9102-z}
#'
#' @examples
#' data(mtcars)
#' x <- mtcars[, c("cyl", "gear", "carb", "hp")]
#' item_guttman(x, lambda4 = FALSE)
#'
#' @examplesIf insight::check_if_installed("psych", quietly = TRUE)
#' item_guttman(x)
#' @export
item_guttman <- function(x, lambda4 = TRUE, verbose = TRUE) {
  if (!is.matrix(x) && !is.data.frame(x)) {
    insight::format_error("`x` needs to be a data frame or matrix.")
  }
  x <- stats::na.omit(as.matrix(x))
  k <- ncol(x)
  if (k < 2) {
    insight::format_error("`x` needs at least two items.")
  }
  if (!is.numeric(x)) {
    insight::format_error("All items in `x` must be numeric.")
  }

  cov_mat <- stats::cov(x)
  total_var <- sum(cov_mat)
  off_diag <- cov_mat
  diag(off_diag) <- 0

  l1 <- 1 - sum(diag(cov_mat)) / total_var
  l2 <- l1 + sqrt(k / (k - 1) * sum(off_diag^2)) / total_var
  l3 <- k / (k - 1) * l1
  l5 <- l1 + 2 * sqrt(max(colSums(off_diag^2))) / total_var
  resid_var <- tryCatch(
    1 / diag(solve(cov_mat)),
    error = function(e) rep(NA_real_, k)
  )
  if (anyNA(resid_var) && verbose) {
    insight::format_alert(
      "The covariance matrix of `x` is singular, `Lambda_6` could not be computed."
    )
  }
  l6 <- 1 - sum(resid_var) / total_var

  l4 <- NA_real_
  if (lambda4) {
    insight::check_if_installed("psych")
    l4 <- psych::splitHalf(x, raw = FALSE, covar = TRUE)$maxrb
  }

  data.frame(
    Lambda_1 = l1,
    Lambda_2 = l2,
    Lambda_3 = l3,
    Lambda_4 = l4,
    Lambda_5 = l5,
    Lambda_6 = l6,
    row.names = NULL
  )
}
