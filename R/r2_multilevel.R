#' @title Level-specific R2 for two-level mixed models
#' @name r2_multilevel
#'
#' @description Computes the proportional reduction in variance at level 1
#'   (within groups) and level 2 (between groups) of a linear mixed model with
#'   one grouping factor, relative to the null (intercept-only) model. Two
#'   measures are returned: the R2 of Snijders and Bosker (1994) and the
#'   proportional reduction of variance (PRV) of Raudenbush and Bryk (2002).
#'
#' @param model A linear mixed model with one grouping factor.
#' @param null_model Optional, the null model (random intercept only, no fixed
#'   effects predictors). If `NULL`, the null model is fitted by updating
#'   `model` with the formula `response ~ 1 + (1 | group)`. This works for
#'   models that `update()` accepts a `formula` for, such as *lme4* and
#'   *glmmTMB* models.
#' @param ... Currently not used.
#'
#' @return A data frame with one row per level and the columns `Level`,
#'   `R2_Snijders_Bosker`, and `PRV_Raudenbush_Bryk`.
#'
#' @details
#' With residual variance \eqn{\sigma^2}, random intercept variance
#' \eqn{\tau^2}, and the harmonic mean of the group sizes \eqn{B}, the
#' measures are, where subscript \eqn{f} denotes the fitted and \eqn{0} the null
#' model:
#'
#' * Snijders-Bosker, level 1: \eqn{1 - (\sigma^2_f + \tau^2_f) / (\sigma^2_0 + \tau^2_0)}
#' * Snijders-Bosker, level 2: \eqn{1 - (\sigma^2_f / B + \tau^2_f) / (\sigma^2_0 / B + \tau^2_0)}
#' * Raudenbush-Bryk, level 1: \eqn{1 - \sigma^2_f / \sigma^2_0}
#'  * Raudenbush-Bryk, level 2: \eqn{1 - \tau^2_f / \tau^2_0}
#'
#' The Snijders-Bosker measures are derived for random intercept models. Both
#' measures can be negative when predictors increase the estimated variance
#' component. For models with random slopes, \eqn{\tau^2} is the random
#' intercept variance, which depends on the centering (zero point) of the
#' predictors with random slopes; therefore, the level 2 measures should be
#' interpreted with caution when those predictors are not meaningfully centered
#' (e.g., group-mean or grand-mean centered).
#'
#' @references
#' - Raudenbush, S. W., and Bryk, A. S. (2002). Hierarchical Linear Models:
#'   Applications and Data Analysis Methods (2nd ed.). Sage.
#' - Snijders, T. A. B., and Bosker, R. J. (1994). Modeled variance in
#'   two-level models. Sociological Methods and Research, 22(3), 342-363.
#'   \doi{10.1177/0049124194022003004}
#'
#' @seealso [`r2_nakagawa()`], [`r2()`]
#'
#' @examplesIf insight::check_if_installed("lme4", quietly = TRUE)
#' model <- lme4::lmer(Sepal.Length ~ Petal.Length + (1 | Species), data = iris)
#' r2_multilevel(model)
#' @export
r2_multilevel <- function(model, null_model = NULL, ...) {
  info <- insight::model_info(model, verbose = FALSE)
  if (!isTRUE(info$is_mixed) || !isTRUE(info$is_linear)) {
    insight::format_error("`r2_multilevel()` requires a linear mixed model.")
  }
  groups <- insight::find_random(model, flatten = TRUE, split_nested = TRUE)
  if (length(groups) != 1L) {
    insight::format_error(
      "`r2_multilevel()` requires a model with exactly one grouping factor."
    )
  }
  if (is.null(null_model)) {
    null_model <- tryCatch(
      stats::update(
        model,
        stats::reformulate(
          sprintf("1 + (1 | %s)", groups),
          response = insight::find_response(model)
        )
      ),
      error = function(e) {
        insight::format_error(
          "Could not fit the null model. Please provide it in `null_model`."
        )
      }
    )
  }

  # variance components
  var_full <- .r2_multilevel_variances(model)
  var_null <- .r2_multilevel_variances(null_model)

  # harmonic mean of group sizes
  group_sizes <- table(insight::get_random(model)[[1]])
  group_sizes <- group_sizes[group_sizes > 0]
  b <- 1 / mean(1 / as.vector(group_sizes))

  data.frame(
    Level = c("Level 1 (within)", "Level 2 (between)"),
    R2_Snijders_Bosker = c(
      1 - (var_full$sigma2 + var_full$tau2) / (var_null$sigma2 + var_null$tau2),
      1 - (var_full$sigma2 / b + var_full$tau2) / (var_null$sigma2 / b + var_null$tau2)
    ),
    PRV_Raudenbush_Bryk = c(
      1 - var_full$sigma2 / var_null$sigma2,
      1 - var_full$tau2 / var_null$tau2
    ),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}


.r2_multilevel_variances <- function(model) {
  list(
    sigma2 = unname(insight::get_variance_residual(model, verbose = FALSE)),
    tau2 = unname(insight::get_variance_intercept(model, verbose = FALSE)[1])
  )
}
