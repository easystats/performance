#' @title Rights and Sterba R2 decomposition for linear mixed models
#' @name r2_rights_sterba
#'
#' @description Decomposes the outcome variance of a linear mixed model with
#'   one grouping factor into variance explained by the fixed effects, by
#'   random slope variation, by random intercept variation, and unexplained
#'   residual variance. The R2 measures are the total (not split by level)
#'   measures of Rights and Sterba (2019).
#'
#' @param model A linear mixed model of class `lmerMod` (package *lme4*) with
#'   one grouping factor.
#' @param ... Currently not used.
#'
#' @return A list with two data frames. `Decomposition` contains the variance
#'   and the proportion of the total variance for the components `fixed`,
#'   `slope variation`, `intercept variation`, and `residual`. `R2` contains
#'   the R2 measures `f` (fixed effects), `v` (random slope variation), `m`
#'   (random intercept variation), `fv` (fixed effects and slope variation), and
#'   `fvm` (fixed effects, slope variation, and intercept variation).
#'
#' @details
#' The total variance is the sum of four components: the variance of the
#' fixed-effects linear predictor (`f`), the variance contributed by random
#' slopes and the random intercept-slope covariance (`v`), the variance
#' contributed by the random intercept (`m`), and the residual variance. With
#' random effects covariance matrix \eqn{\mathbf{T}} and random effects design
#' matrix \eqn{\mathbf{Z}} (including the intercept column), `v` is
#' \eqn{\mathrm{tr}(\mathbf{T}\,\mathrm{Var}(\mathbf{Z}))} and `m` is
#' \eqn{\bar{\mathbf{z}}^\top \mathbf{T}\,\bar{\mathbf{z}}}, where
#' \eqn{\bar{\mathbf{z}}} contains the column means of \eqn{\mathbf{Z}}. Rights
#' and Sterba define `m` as the variation of the cluster means, so `m` is not
#' zero in a model without a random intercept if a random slope variable has a
#' non-zero mean. With prior weights, the residual variance is the mean of
#' \eqn{\sigma^2 / w_i}. These
#' are the measures that the *r2mlm* package returns for models without
#' cluster-mean centered predictors. The split of `f` into within-cluster and
#' between-cluster parts and the level-specific R2 measures need to know which
#' predictors are cluster-mean centered. These are not computed here; use
#' `r2mlm::r2mlm()` for them.
#'
#' @references
#' - Rights, J. D., and Sterba, S. K. (2019). Quantifying explained variance in
#'   multilevel models: An integrative framework for defining R-squared
#'   measures. Psychological Methods, 24(3), 309-338.
#'   \doi{10.1037/met0000184}
#' - Rights, J. D., and Sterba, S. K. (2020). New recommendations on the use of
#'   R-squared differences in multilevel model comparisons. Multivariate
#'   Behavioral Research, 55(4), 568-599. \doi{10.1080/00273171.2019.1660605}
#'
#' @seealso [`r2_nakagawa()`]
#'
#' @examplesIf require("lme4")
#' model <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = lme4::sleepstudy)
#' r2_rights_sterba(model)
#' @export
r2_rights_sterba <- function(model, ...) {
  UseMethod("r2_rights_sterba")
}


#' @export
r2_rights_sterba.default <- function(model, ...) {
  insight::format_error(sprintf(
    "`r2_rights_sterba()` supports linear mixed models of class `lmerMod`, not `%s`.",
    class(model)[1]
  ))
}


#' @export
r2_rights_sterba.lmerMod <- function(model, ...) {
  insight::check_if_installed("lme4")

  vc <- lme4::VarCorr(model)
  if (length(vc) != 1L) {
    insight::format_error(
      "`r2_rights_sterba()` requires a model with exactly one random effects term, e.g. `(1 + x | group)`."
    )
  }
  tau <- unclass(vc[[1]])
  attr(tau, "stddev") <- NULL
  attr(tau, "correlation") <- NULL
  # with prior weights, the residual variance of case i is sigma^2 / w_i
  w <- stats::weights(model)
  sigma2 <- stats::sigma(model)^2 * mean(1 / w[w > 0])

  # fixed effects linear predictor
  coefs <- lme4::fixef(model)
  x <- lme4::getME(model, "X")[, names(coefs), drop = FALSE]
  var_fixed <- stats::var(as.vector(x %*% coefs))

  # random effects design matrix of the single term
  z <- as.matrix(lme4::getME(model, "mmList")[[1]])
  z <- z[, colnames(tau), drop = FALSE]
  var_slopes <- sum(tau * stats::var(z))
  z_mean <- colMeans(z)
  var_intercept <- as.numeric(t(z_mean) %*% tau %*% z_mean)

  var_total <- var_fixed + var_slopes + var_intercept + sigma2
  variances <- c(var_fixed, var_slopes, var_intercept, sigma2)

  list(
    Decomposition = data.frame(
      Component = c("fixed", "slope variation", "intercept variation", "residual"),
      Variance = variances,
      Proportion = variances / var_total,
      stringsAsFactors = FALSE
    ),
    R2 = data.frame(
      Measure = c("f", "v", "m", "fv", "fvm"),
      R2 = c(
        var_fixed, var_slopes, var_intercept,
        var_fixed + var_slopes, var_fixed + var_slopes + var_intercept
      ) / var_total,
      stringsAsFactors = FALSE
    )
  )
}
