#' @title Test random effects of mixed models
#' @name check_random
#'
#' @description Tests each random effects term of a mixed model with a
#' likelihood ratio test against the model without this term, similar to
#' `lmerTest::ranova()`. A term is tested with all its random slopes and
#' correlations.
#'
#' @param x A mixed model of class `lmerMod`, `glmerMod` (**lme4**) or
#' `glmmTMB` (**glmmTMB**). Only the conditional model of `glmmTMB` models is
#' tested.
#' @param ... Currently not used.
#'
#' @return A data frame with class `check_random` and one row per random
#' effects term. Columns are the term (`Term`), the log-likelihoods of the full
#' model and the model without the term (`LogLik_full`, `LogLik_reduced`), the
#' test statistic (`Chi2`), the degrees of freedom (`df`), the p-value of the
#' chi-squared test (`p`), and the p-value that accounts for the null variance
#' being on the boundary of the parameter space (`p_boundary`).
#'
#' @details
#' Each term is removed from the model, and the reduced model is refitted. If
#' the removed term is the only random effects term, the reduced model is a
#' linear or generalized linear model without random effects. Linear mixed
#' models are refitted with maximum likelihood (not REML).
#'
#'
#' For instance, the full model from the examples below is
#' `diameter ~ 1 + (1 | plate) + (1 | sample)`. In the output,
#'
#' * the `(1 | plate)` row compares the full model with `diameter ~ 1 + (1 | sample)`.
#'   The likelihood-ratio statistic is 105.00 with 1 degree of freedom.
#' * The `(1 | sample)` row compares the full model with `diameter ~ 1 + (1 | plate)`.
#'   The likelihood-ratio statistic is 279.44 with 1 degree of freedom.
#'
#' Both boundary-adjusted p-values are below .001. Each result supports
#' retaining the tested term, conditional on the other term and the model
#' assumptions. A large p-value by itself would leave the case for dropping a
#' term inconclusive.
#'
#' Under the null hypothesis, a variance is zero and lies on the boundary of
#' the parameter space. The likelihood ratio statistic then follows a mixture
#' of chi-squared distributions, and the standard chi-squared test is
#' conservative (_Self and Liang 1987_; _Stram and Lee 1994_). If a term has a
#' single variance parameter (`df = 1`), `p_boundary` is half of `p`, which is
#' the p-value of the 50:50 mixture of chi-squared distributions with 0 and 1
#' degrees of freedom. For terms with several parameters (random slopes with
#' correlations), the mixture weights depend on the model, and `p_boundary` is
#' equal to `p`, which is an upper bound.
#'
#' Tests for the variance of random effects have low power for few grouping
#' levels. Models that are not fitted by maximum likelihood or that do not
#' converge can give unreliable results. See [`check_singularity()`] to check
#' for boundary fits of the full model.
#'
#' @references
#' - Self, S. G., & Liang, K. Y. (1987). Asymptotic properties of maximum
#'   likelihood estimators and likelihood ratio tests under nonstandard
#'   conditions. Journal of the American Statistical Association, 82(398),
#'   605-610. \doi{10.1080/01621459.1987.10478472}
#' - Stram, D. O., & Lee, J. W. (1994). Variance components testing in the
#'   longitudinal mixed effects model. Biometrics, 50(4), 1171-1177.
#'   \doi{10.2307/2533455}
#'
#' @examplesIf insight::check_if_installed("lme4", quietly = TRUE)
#' data(sleepstudy, package = "lme4")
#' m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
#' check_random(m)
#'
#' data(Penicillin, package = "lme4")
#' m <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
#' check_random(m)
#' @export
check_random <- function(x, ...) {
  UseMethod("check_random")
}


#' @export
check_random.default <- function(x, ...) {
  insight::format_error(
    "`check_random()` supports mixed models of class `lmerMod`, `glmerMod` and `glmmTMB`."
  )
}


#' @export
check_random.merMod <- function(x, ...) {
  insight::check_if_installed(c("lme4", "reformulas"))
  if (lme4::isLMM(x)) {
    x <- lme4::refitML(x)
  }
  .check_random(x)
}


#' @export
check_random.glmmTMB <- function(x, ...) {
  insight::check_if_installed(c("glmmTMB", "reformulas"))
  if (isTRUE(x$modelInfo$REML)) {
    x <- stats::update(x, REML = FALSE)
  }
  .check_random(x)
}


# helpers --------------------------------------

.check_random <- function(x) {
  bars <- reformulas::findbars(stats::formula(x))
  if (length(bars) == 0) {
    insight::format_error("The model has no random effects.")
  }
  ll_full <- stats::logLik(x)

  rows <- lapply(bars, function(bar) {
    term <- paste0("(", insight::safe_deparse(bar), ")")
    reduced <- .safe(stats::update(
      x,
      stats::as.formula(paste(". ~ . -", term)),
      evaluate = TRUE
    ))
    if (
      is.null(reduced) ||
        length(reformulas::findbars(stats::formula(reduced))) == length(bars)
    ) {
      if (length(bars) > 1L) {
        insight::format_error(
          paste0("Could not refit the model without the random effects term ", term, ".")
        )
      }
      reduced <- .check_random_fixed(x)
    }
    ll_reduced <- stats::logLik(reduced)
    chi2 <- max(0, 2 * (as.numeric(ll_full) - as.numeric(ll_reduced)))
    df_diff <- as.numeric(attr(ll_full, "df") - attr(ll_reduced, "df"))
    p <- stats::pchisq(chi2, df = df_diff, lower.tail = FALSE)
    data.frame(
      Term = term,
      LogLik_full = as.numeric(ll_full),
      LogLik_reduced = as.numeric(ll_reduced),
      Chi2 = chi2,
      df = df_diff,
      p = p,
      p_boundary = if (df_diff == 1) p / 2 else p,
      stringsAsFactors = FALSE
    )
  })

  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  class(out) <- c("check_random", "data.frame")
  out
}


# Model without any random effect, used if the last term is dropped
.check_random_fixed <- function(x) {
  fixed_formula <- reformulas::nobars(stats::formula(x))
  dat <- insight::get_data(x, verbose = FALSE)
  if (inherits(x, "glmmTMB")) {
    return(stats::update(x, fixed_formula))
  }
  if (inherits(x, "glmerMod")) {
    return(stats::glm(fixed_formula, data = dat, family = stats::family(x)))
  }
  stats::lm(fixed_formula, data = dat)
}


#' @export
print.check_random <- function(x, digits = 3, ...) {
  out <- as.data.frame(x)
  out$LogLik_full <- NULL
  out$LogLik_reduced <- NULL

  caption <- "Tests of random effects"
  footer <- "Likelihood ratio tests against the model without the term.\n`p_boundary` accounts for the null variance being on the boundary."

  cat(
    insight::export_table(
      insight::format_table(out, digits = digits, ...),
      caption = caption,
      footer = footer,
      ...
    )
  )
  invisible(x)
}


#' @export
print_html.check_random <- function(x, digits = 3, ...) {
  out <- as.data.frame(x)
  out$LogLik_full <- NULL
  out$LogLik_reduced <- NULL

  caption <- "Tests of random effects"
  footer <- "Likelihood ratio tests against the model without the term.<br>`p_boundary` accounts for the null variance being on the boundary."

  cat(
    insight::export_table(
      insight::format_table(out, digits = digits, ...),
      caption = caption,
      footer = footer,
      format = .check_format_backend(...),
      ...
    )
  )
  invisible(x)
}


#' @export
print_md.check_random <- function(x, digits = 3, ...) {
  out <- as.data.frame(x)
  out$LogLik_full <- NULL
  out$LogLik_reduced <- NULL

  caption <- "Tests of random effects"
  footer <- "Likelihood ratio tests against the model without the term.\n`p_boundary` accounts for the null variance being on the boundary."

  insight::export_table(
    insight::format_table(out, digits = digits, ...),
    caption = caption,
    footer = footer,
    format = "markdown",
    ...
  )
}
