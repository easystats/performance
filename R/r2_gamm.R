# R2 for generalized additive mixed models (GAMMs) --------------------------

# `gamm4::gamm4()` and `mgcv::gamm()` return a list with a `gam` object (the
# fixed effects and the smooth terms) and a mixed model object (`mer` or
# `lme`), in which the smooth terms are fitted as random effects. Neither
# component alone contains all explained variance. The `gam` component omits
# the random effects, and variance components of the mixed model object mix
# smooth terms with random effects. R2 is therefore computed from predictions.

#' @export
r2.gamm4 <- function(model, ci = NULL, verbose = TRUE, ...) {
  if (!is.null(ci) && !is.na(ci)) {
    if (isTRUE(verbose)) {
      insight::format_warning("Confidence intervals are not yet supported for GAMMs.")
    }
    ci <- NULL
  }

  pred <- .gamm_predictions(model)

  if (is.null(pred)) {
    return(r2.default(model, ci = ci, verbose = verbose, ...))
  }

  # no (non-zero) random effects: the mixed model is the additive model, and the
  # generic R2 of the fitted values applies
  if (isTRUE(all.equal(pred$mu_cond, pred$mu_fixed, tolerance = 1e-8))) {
    out <- list(
      R2 = c(R2 = 1 - sum((pred$y - pred$mu_cond)^2) / sum((pred$y - mean(pred$y))^2))
    )
    class(out) <- c("r2_generic", class(out))
    return(out)
  }

  # variance of conditional predictions (fixed effects, smooth terms and random
  # effects), of marginal predictions (fixed effects and smooth terms), and of
  # the residuals of the conditional predictions. Both R2 values share the
  # denominator, so that their difference is the variance explained by the
  # random effects.
  var_cond <- stats::var(pred$mu_cond)
  var_fixed <- stats::var(pred$mu_fixed)
  var_resid <- stats::var(pred$y - pred$mu_cond)

  r2_conditional <- var_cond / (var_cond + var_resid)
  r2_marginal <- var_fixed / (var_cond + var_resid)

  names(r2_conditional) <- "Conditional R2"
  names(r2_marginal) <- "Marginal R2"

  structure(
    list(R2_conditional = r2_conditional, R2_marginal = r2_marginal),
    class = c("r2_nakagawa", "list")
  )
}

#' @export
r2.gamm <- r2.gamm4


# Returns the response, the conditional predictions (including random effects)
# and the marginal predictions (excluding random effects), all on the response
# scale.
.gamm_predictions <- function(model) {
  gam_model <- model$gam
  mixed_model <- if (inherits(model, "gamm4")) model$mer else model$lme
  if (is.null(gam_model) || is.null(mixed_model)) {
    return(NULL)
  }

  .safe({
    mu_fixed <- as.numeric(stats::predict(gam_model, type = "response"))
    if (inherits(model, "gamm4")) {
      mu_cond <- as.numeric(stats::fitted(mixed_model))
    } else {
      # fitted values of the working linear mixed model are on the link scale
      mu_cond <- as.numeric(gam_model$family$linkinv(stats::fitted(mixed_model)))
    }
    y <- as.numeric(gam_model$y)
    if (length(unique(lengths(list(y, mu_fixed, mu_cond)))) == 1L) {
      list(y = y, mu_cond = mu_cond, mu_fixed = mu_fixed)
    }
  })
}
