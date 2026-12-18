#' @title Check overdispersion (and underdispersion) of GL(M)M's
#' @name check_overdispersion
#'
#' @description `check_overdispersion()` checks generalized linear (mixed)
#'   models for overdispersion (and underdispersion).
#'
#' @param x Fitted model of class `merMod`, `glmmTMB`, `glm`, or `glm.nb`
#'   (package **MASS**), `zeroinfl` or `hurdle` (package **pscl**), or an object
#'   returned by `simulate_residuals()`.
#' @param residual_type Character, indicating the type of residuals to be used
#' for overdispersion tests. For mixed models, the default is `"simulated"`,
#' which uses simulated residuals. These are based on [`simulate_residuals()`],
#' using the **DHARMa** package. For `glm`, the default is `"simulated"` for
#' Bernoulli, binomial and negative-binomial models. Set `residual_type = "normal"`
#' to always use regular (i.e. non-simulated) residuals to assess overdispersion.
#' @param verbose Toggle warnings and messages.
#'
#' @inheritParams check_zeroinflation
#'
#' @return A list with results from the overdispersion test, like chi-squared
#'   statistics, p-value or dispersion ratio.
#'
#' @details Overdispersion occurs when the observed variance is higher than the
#' variance of a theoretical model. For Poisson models, variance increases
#' with the mean and, therefore, variance usually (roughly) equals the mean
#' value. If the variance is much higher, the data are "overdispersed". A less
#' common case is underdispersion, where the variance is much lower than the
#' mean.
#'
#' @section Interpretation of the Dispersion Ratio:
#' If the dispersion ratio is close to one, a Poisson model fits well to the
#' data. Dispersion ratios larger than one indicate overdispersion, thus a
#' negative binomial model or similar might fit better to the data. Dispersion
#' ratios much smaller than one indicate underdispersion. A p-value < .05
#' indicates either overdispersion or underdispersion (the first being more common).
#'
#' @section Overdispersion in Poisson Models:
#' For Poisson models, the overdispersion test is based on the code from
#' _Gelman and Hill (2007), page 115_.
#'
#' @section Overdispersion in Negative Binomial or Zero-Inflated Models:
#' For negative binomial (mixed) models or models with zero-inflation component,
#' the overdispersion test is based simulated residuals (see [`simulate_residuals()`]).
#' `simulate_residuals()` does not support `zeroinfl` and `hurdle` models
#' (package **pscl**). For these models, the test uses the Pearson residuals and
#' the residual degrees of freedom of the model.
#'
#' @section Overdispersion in Quasi-Poisson and Quasi-Binomial Models:
#' Models with a `quasipoisson` or `quasibinomial` family already estimate a
#' dispersion parameter, and their standard errors account for it. For these
#' models, `check_overdispersion()` gives a warning (unless `verbose = FALSE`).
#' The returned statistic is the unscaled Pearson chi-squared test, which
#' compares the residuals with the variance of a Poisson or binomial model. For
#' a model fitted with `stats::glm()`, the dispersion ratio then equals
#' `summary(model)$dispersion`, also when coefficients are aliased. For a
#' `feglm()` model (package **fixest**), it equals the estimated dispersion of
#' the model. Both hold up to the fitting tolerance.
#' Simulated residuals are not used, because they are not available for quasi
#' families.
#'
#' @section Overdispersion in Mixed Models:
#' For `merMod`- and `glmmTMB`-objects, `check_overdispersion()`
#' is based on the code in the
#' [GLMM FAQ](http://bbolker.github.io/mixedmodels-misc/glmmFAQ.html),
#' section *How can I deal with overdispersion in GLMMs?*. Note that this
#' function only returns an *approximate* estimate of an overdispersion
#' parameter. Using this approach would be inaccurate for zero-inflated or
#' negative binomial mixed models (fitted with `glmmTMB`), thus, in such cases,
#' the overdispersion test is based on [`simulate_residuals()`] (which is identical
#' to `check_overdispersion(simulate_residuals(model))`).
#'
#' @inheritSection check_zeroinflation Tests based on simulated residuals
#'
#' @section How to fix Overdispersion:
#' Overdispersion can be fixed by either modeling the dispersion parameter, or
#' by choosing a different distributional family (like Quasi-Poisson, or
#' negative binomial, see _Gelman and Hill (2007), pages 115-116_).
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @references
#' - Bolker B et al. (2017):
#'  [GLMM FAQ.](http://bbolker.github.io/mixedmodels-misc/glmmFAQ.html)
#'
#' - Gelman, A., and Hill, J. (2007). Data analysis using regression and
#'  multilevel/hierarchical models. Cambridge; New York: Cambridge University
#'  Press.
#'
#' @examplesIf getRversion() >= "4.0.0" && require("glmmTMB")
#' data(Salamanders, package = "glmmTMB")
#' m <- glm(count ~ spp + mined, family = poisson, data = Salamanders)
#' check_overdispersion(m)
#' @export
check_overdispersion <- function(x, ...) {
  UseMethod("check_overdispersion")
}


# default -----------------------

#' @export
check_overdispersion.default <- function(x, ...) {
  .is_model_valid(x)
  insight::format_error(
    paste0(
      "`check_overdisperion()` not yet implemented for models of class `",
      class(x)[1],
      "`."
    )
  )
}


# Methods -----------------------------

#' @export
plot.check_overdisp <- function(x, ...) {
  insight::check_if_installed(c("see", "graphics"), "for overdispersion plots")
  obj_name <- attr(x, "object_name", exact = TRUE)
  model <- NULL

  if (!is.null(obj_name)) {
    model <- .safe(get(obj_name, envir = parent.frame()))
    if (is.null(model)) {
      # second try, global env
      model <- .safe(get(obj_name, envir = globalenv()))
    }
  }

  # detect residual type
  residual_type <- if (isTRUE(attr(x, "simulated"))) "simulated" else NULL

  if (!is.null(model)) {
    x <- .model_diagnostic_overdispersion(model, residual_type = residual_type, ...)
    class(x) <- c("see_check_overdisp", "data.frame")
    attr(x, "colors") <- list(...)$colors
    attr(x, "line_size") <- list(...)$size_line
    attr(x, "overdisp_type") <- list(...)$plot_type
    graphics::plot(x, ...)
  }
}

#' @export
print.check_overdisp <- function(x, digits = 3, ...) {
  orig_x <- x

  # save for later use
  disp_ratio <- x$dispersion_ratio

  x$dispersion_ratio <- sprintf("%.*f", digits, x$dispersion_ratio)
  if (!is.null(x$chisq_statistic)) {
    x$chisq_statistic <- sprintf("%.*f", digits, x$chisq_statistic)
  }

  x$p_value <- pval <- round(x$p_value, digits = digits)
  if (x$p_value < 0.001) {
    x$p_value <- "< 0.001"
  }

  maxlen <- max(
    nchar(x$dispersion_ratio),
    nchar(x$chisq_statistic),
    nchar(x$p_value)
  )

  # using simulated residuals?
  if (isTRUE(attr(x, "simulated"))) {
    sim_string <- " (using simulated residuals)"
  } else {
    sim_string <- ""
  }

  insight::print_color(paste0("# Overdispersion test", sim_string, "\n\n"), "blue")
  if (is.null(x$chisq_statistic)) {
    cat(sprintf(
      " dispersion ratio = %s\n",
      format(x$dispersion_ratio, justify = "right", width = maxlen)
    ))
    cat(sprintf(
      "          p-value = %s\n\n",
      format(x$p_value, justify = "right", width = maxlen)
    ))
  } else {
    cat(sprintf(
      "       dispersion ratio = %s\n",
      format(x$dispersion_ratio, justify = "right", width = maxlen)
    ))
    cat(sprintf(
      "  Pearson's Chi-Squared = %s\n",
      format(x$chisq_statistic, justify = "right", width = maxlen)
    ))
    cat(sprintf(
      "                p-value = %s\n\n",
      format(x$p_value, justify = "right", width = maxlen)
    ))
  }

  # quasi families already account for the dispersion
  quasi_family <- attr(x, "quasi_family", exact = TRUE)
  if (is.null(quasi_family)) {
    quasi_note <- ""
  } else {
    quasi_note <- paste0(
      " The `",
      quasi_family,
      "` model already estimates the dispersion, so its standard errors account for it."
    )
  }

  if (pval > 0.05) {
    message("No overdispersion detected.")
  } else if (disp_ratio > 1) {
    message("Overdispersion detected.", quasi_note)
  } else {
    message("Underdispersion detected.", quasi_note)
  }

  invisible(orig_x)
}


# Overdispersion for classical models -----------------------------

#' @rdname check_overdispersion
#' @export
check_overdispersion.glm <- function(x, residual_type = NULL, verbose = TRUE, ...) {
  # model info
  info <- insight::model_info(x)
  obj_name <- insight::safe_deparse_symbol(substitute(x))

  # check whether simulated residuals should be used or not
  use_simulated <- .use_simulated_residuals(x, residual_type, info)

  if (use_simulated) {
    return(check_overdispersion(simulate_residuals(x, ...), object_name = obj_name, ...))
  }

  # check if we have poisson - need this for models not supported by DHARMa
  if (!info$is_count && !info$is_binomial) {
    insight::format_error(
      "Overdispersion checks can only be used for models from Poisson families or binomial families with trials > 1."
    )
  }

  # check for Bernoulli
  if (info$is_bernoulli) {
    insight::format_error("Overdispersion checks cannot be used for Bernoulli models.")
  }

  # quasi families already estimate a dispersion parameter
  quasi_family <- NULL
  if (isTRUE(info$family %in% c("quasipoisson", "quasibinomial"))) {
    quasi_family <- info$family
    if (verbose) {
      reference_family <- ifelse(info$family == "quasipoisson", "Poisson", "binomial")
      insight::format_warning(
        paste0(
          "The model uses the `",
          quasi_family,
          "` family, which already estimates a dispersion parameter. Its standard errors account for the dispersion."
        ),
        paste0(
          "The test compares the residuals with the variance of a ",
          reference_family,
          " model. Simulated residuals are not available for quasi families, so the test uses Pearson residuals."
        )
      )
    }
  }

  # `df.residual()` leaves out aliased coefficients and subtracts the fixed
  # effects of fixest models. glmx has no method, and for svyglm it returns a
  # design-based value (the design df plus 1 minus the coefficients), not one
  # based on the observations, so count the parameters for these instead
  rdf <- NULL
  if (!inherits(x, "svyglm")) {
    rdf <- .safe(stats::df.residual(x))
  }
  if (is.null(rdf)) {
    n <- stats::nobs(x)
    k <- length(insight::find_parameters(x, effects = "fixed", flatten = TRUE))
    rdf <- n - k
  }

  # use the model's own Pearson residuals - computing them by hand from
  # `get_response()` is wrong for a two-column `cbind()` response and ignores
  # prior weights, so stop if the model has none
  residual_error <- NULL
  if (inherits(x, "glmx")) {
    zi <- .pearson_residuals_glmx(x)
  } else {
    zi <- tryCatch(
      insight::get_residuals(x, type = "pearson", verbose = FALSE),
      error = function(e) {
        # with `options(easystats_errors = TRUE)`, raise the error again, so
        # that its message and call come through as with `.safe()`
        if (isTRUE(getOption("easystats_errors", FALSE))) {
          stop(e)
        }
        e
      }
    )
    if (inherits(zi, "error")) {
      residual_error <- conditionMessage(zi)
      zi <- NULL
    }
  }
  if (is.null(zi)) {
    insight::format_error(
      paste0(
        "Pearson residuals are not available for models of class `",
        class(x)[1],
        "`, so `check_overdispersion()` cannot compute the overdispersion test."
      ),
      if (!is.null(residual_error)) paste0("The error was: ", residual_error)
    )
  }
  # residuals of models with `na.action = na.exclude` are padded with NA
  chisq <- sum(zi^2, na.rm = TRUE)
  ratio <- chisq / rdf
  p.value <- stats::pchisq(chisq, df = rdf, lower.tail = FALSE)

  out <- list(
    chisq_statistic = chisq,
    dispersion_ratio = ratio,
    residual_df = rdf,
    p_value = p.value
  )

  class(out) <- c("check_overdisp", "see_check_overdisp")
  attr(out, "object_name") <- obj_name
  attr(out, "quasi_family") <- quasi_family

  out
}

#' @export
check_overdispersion.zeroinfl <- function(x, ...) {
  # models from package **pscl** are not supported by DHARMa, so use the
  # Pearson residuals of the model. The residual df of pscl count the theta
  # parameters of negative binomial models and only rows with positive weights
  zi <- stats::residuals(x, type = "pearson")
  rdf <- stats::df.residual(x)
  chisq <- sum(zi^2, na.rm = TRUE)

  out <- list(
    chisq_statistic = chisq,
    dispersion_ratio = chisq / rdf,
    residual_df = rdf,
    p_value = stats::pchisq(chisq, df = rdf, lower.tail = FALSE)
  )

  class(out) <- c("check_overdisp", "see_check_overdisp")
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(x))
  out
}

#' @export
check_overdispersion.hurdle <- check_overdispersion.zeroinfl

#' @export
check_overdispersion.fixest <- check_overdispersion.glm

#' @export
check_overdispersion.fixest_multi <- function(x, verbose = TRUE, ...) {
  lapply(x, check_overdispersion.fixest, verbose = verbose, ...)
}

#' @export
check_overdispersion.glmx <- check_overdispersion.glm


# glmx has no `residuals()` method, so `residuals(type = "pearson")` returns
# the stored `$residuals`, which are the deviance contributions of each
# observation. Compute the Pearson residuals from the family at the estimated
# extra parameter instead. `x$weights` holds the prior weights times the number
# of trials for a binomial `cbind()` response. glmx stores `NULL` when these
# weights are a numeric (not integer) vector of ones, so use 1 then.
.pearson_residuals_glmx <- function(x) {
  fam <- x$family$glm
  is_negbin <- startsWith(fam$family, "Negative Binomial")
  if (!is_negbin && fam$family != "binomial") {
    insight::format_error(paste0(
      "Overdispersion checks for `glmx` models are only available for ",
      "negative binomial and binomial families, not for the `",
      fam$family,
      "` family."
    ))
  }
  y <- x$y
  if (is.null(y)) {
    insight::format_error(
      "The `glmx` model has no stored response. Refit it with `y = TRUE`."
    )
  }
  w <- x$weights
  if (is.null(w)) {
    w <- 1
  }
  if (!is_negbin) {
    # a factor, 0/1 or logical response, or one trial per row of a `cbind()`
    # response
    is_bernoulli <- if (is.null(dim(y))) {
      is.factor(y) || all(y %in% c(0, 1))
    } else {
      all(rowSums(y) == 1)
    }
    if (is_bernoulli) {
      insight::format_error("Overdispersion checks cannot be used for Bernoulli models.")
    }
  }
  if (!is.null(dim(y))) {
    y <- y[, 1] / rowSums(y)
  }
  mu <- stats::fitted(x)
  (y - mu) * sqrt(w) / sqrt(fam$variance(mu))
}


# mfx models ------------------------------

#' @export
check_overdispersion.poissonmfx <- function(x, ...) {
  check_overdispersion(x$fit, ...)
}

#' @export
check_overdispersion.poissonirr <- check_overdispersion.poissonmfx

#' @export
check_overdispersion.negbinirr <- check_overdispersion.poissonmfx

#' @export
check_overdispersion.negbinmfx <- check_overdispersion.poissonmfx

#' @export
check_overdispersion.model_fit <- check_overdispersion.poissonmfx


# Overdispersion for mixed models ---------------------------

#' @export
check_overdispersion.merMod <- function(x, residual_type = NULL, ...) {
  # for certain distributions, simulated residuals are more accurate
  info <- insight::model_info(x)
  obj_name <- insight::safe_deparse_symbol(substitute(x))

  # validate argument
  if (!is.null(residual_type)) {
    insight::validate_argument(residual_type, c("normal", "simulated"))
  }

  # always use simulated residuals by default
  if (is.null(residual_type) || identical(residual_type, "simulated")) {
    return(check_overdispersion(simulate_residuals(x, ...), object_name = obj_name, ...))
  }

  rdf <- stats::df.residual(x)
  rp <- insight::get_residuals(x, type = "pearson")

  # check if pearson residuals are available
  if (insight::is_empty_object(rp)) {
    return(check_overdispersion(simulate_residuals(x, ...), object_name = obj_name, ...))
  }

  # residuals of models with `na.action = na.exclude` are padded with NA
  Pearson.chisq <- sum(rp^2, na.rm = TRUE)
  prat <- Pearson.chisq / rdf
  pval <- stats::pchisq(Pearson.chisq, df = rdf, lower.tail = FALSE)

  out <- list(
    chisq_statistic = Pearson.chisq,
    dispersion_ratio = prat,
    residual_df = rdf,
    p_value = pval
  )

  class(out) <- c("check_overdisp", "see_check_overdisp")
  attr(out, "object_name") <- obj_name

  out
}

#' @export
check_overdispersion.negbin <- check_overdispersion.merMod

#' @export
check_overdispersion.glmmTMB <- check_overdispersion.merMod

#' @export
check_overdispersion.sdmTMB <- function(x, ...) {
  obj_name <- insight::safe_deparse_symbol(substitute(x))
  check_overdispersion(simulate_residuals(x), object_name = obj_name, ...)
}


# simulated residuals -----------------------------

#' @rdname check_overdispersion
#' @export
check_overdispersion.performance_simres <- function(x, alternative = "two.sided", ...) {
  alternative <- insight::validate_argument(
    alternative,
    c("two.sided", "less", "greater")
  )

  # check for special arguments - we may pass "object_name" from other methods
  dots <- list(...)
  if (is.null(dots$object_name)) {
    obj_name <- insight::safe_deparse_symbol(substitute(x))
  } else {
    obj_name <- dots$object_name
  }

  # statistics function
  variance <- stats::sd(x$simulatedResponse)^2
  dispersion <- function(i) stats::var(i - x$fittedPredictedResponse) / variance

  # compute test results
  result <- .simres_statistics(x, statistic_fun = dispersion, alternative = alternative)

  out <- list(
    dispersion_ratio = result$observed / mean(result$simulated),
    p_value = result$p
  )

  class(out) <- c("check_overdisp", "see_check_overdisp")
  attr(out, "object_name") <- obj_name
  attr(out, "simulated") <- TRUE

  out
}

#' @export
check_overdispersion.DHARMa <- check_overdispersion.performance_simres
