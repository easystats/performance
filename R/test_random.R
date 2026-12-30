#' @title Test random effects of mixed models
#' @name test_random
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
#' @return A data frame with class `test_random` and one row per random
#' effects term. Columns are the term (`Term`), the log-likelihoods of the full
#' model and the model without the term (`LogLik_full`, `LogLik_reduced`), the
#' test statistic (`Chi2`), the degrees of freedom (`df`), the p-value of the
#' chi-squared test (`p`), and the p-value that accounts for the null variance
#' being on the boundary of the parameter space (`p_boundary`).
#'
#' @details
#' Each term is removed from the model, and the reduced model is refitted. The
#' reduced model keeps the fixed effects and all other random effects terms of
#' the full model. If the removed term is the only random effects term, the
#' reduced model is a linear or generalized linear model without random
#' effects. For **lme4** models, this model uses the response, the fixed
#' effects, the weights and the offset of the full model. For negative binomial
#' models from `lme4::glmer.nb()`, the reduced models estimate the dispersion
#' parameter (theta) again. Models with a fixed theta, such as
#' `glmer(..., family = MASS::negative.binomial(theta = 2))`, keep theta fixed
#' in all reduced models. Mixed models fitted by REML are refitted by maximum
#' likelihood.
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
#' Nested terms, such as `(1 | a/b)`, are split into `(1 | b:a)` and `(1 | a)`,
#' and each part is tested separately. Double-bar terms of **lme4** models are
#' split as well: `(x || g)` gives `(1 | g)` and `(0 + x | g)`. Terms with a
#' covariance structure, such as `diag(x | g)`, keep this structure in the
#' reduced models and are tested as a whole. **glmmTMB** fits `(x || g)` as
#' `diag(x | g)`, so this term is tested as a whole. Smooth terms of
#' **glmmTMB** models, such as `s(x)`, are not tested and stay in all reduced
#' models.
#'
#' The reduced models must use the same observations as the full model.
#' `test_random()` stops with an error if missing values in a grouping
#' variable change the number of observations.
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
#' test_random(m)
#'
#' data(Penicillin, package = "lme4")
#' m <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
#' test_random(m)
#' @export
test_random <- function(x, ...) {
  UseMethod("test_random")
}


#' @export
test_random.default <- function(x, ...) {
  insight::format_error(
    "`test_random()` supports mixed models of class `lmerMod`, `glmerMod` and `glmmTMB`."
  )
}


#' @export
test_random.merMod <- function(x, ...) {
  insight::check_if_installed(c("lme4", "reformulas"))
  if (lme4::isLMM(x)) {
    x <- lme4::refitML(x)
  }
  .test_random(x)
}


#' @export
test_random.glmmTMB <- function(x, ...) {
  insight::check_if_installed(c("glmmTMB", "reformulas"))
  if (isTRUE(x$modelInfo$REML)) {
    x <- .test_random_update(x, REML = FALSE)
    if (is.null(x)) {
      insight::format_error("Could not refit the model with maximum likelihood.")
    }
  }
  .test_random(x)
}


# helpers --------------------------------------

.test_random <- function(x) {
  re <- .test_random_terms(x)
  n_terms <- length(re$terms)
  if (n_terms == 0) {
    insight::format_error("The model has no random effects.")
  }
  ll_full <- stats::logLik(x)
  if (!is.finite(ll_full)) {
    # e.g. lmer() with zero weights
    insight::format_error("The log-likelihood of the model is not finite.")
  }
  # rows of the model frame, because nobs() of glm() ignores zero weights
  n_full <- nrow(stats::model.frame(x))

  rows <- lapply(seq_len(n_terms), function(i) {
    term <- re$labels[i]
    if (n_terms == 1L) {
      reduced <- .safe(.test_random_fixed(x, re$fixed))
    } else {
      reduced <- .test_random_update(x, .test_random_formula(re$fixed, re$terms[-i]))
    }
    if (is.null(reduced)) {
      insight::format_error(
        paste0("Could not refit the model without the random effects term ", term, ".")
      )
    }
    n_reduced <- nrow(stats::model.frame(reduced))
    if (n_reduced != n_full) {
      insight::format_error(paste0(
        "The model without the random effects term ",
        term,
        " uses ",
        n_reduced,
        " observations, and the full model uses ",
        n_full,
        " observations. ",
        "Remove observations with missing values in the grouping variables before fitting the model."
      ))
    }
    ll_reduced <- stats::logLik(reduced)
    if (!is.finite(ll_reduced)) {
      insight::format_error(paste0(
        "The log-likelihood of the model without the random effects term ",
        term,
        " is not finite."
      ))
    }
    chi2 <- max(0, 2 * (as.numeric(ll_full) - as.numeric(ll_reduced)))
    df_reduced <- as.numeric(attr(ll_reduced, "df"))
    if (n_terms == 1L && .is_fixed_theta_nb(x)) {
      # lme4 counts the fixed theta as a parameter, logLik.glm() does not
      df_reduced <- df_reduced + 1
    }
    df_diff <- as.numeric(attr(ll_full, "df")) - df_reduced
    if (df_diff < 1) {
      insight::format_error(paste0(
        "The model without the random effects term ",
        term,
        " has as many parameters as the full model."
      ))
    }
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
  class(out) <- c("test_random", "data.frame")
  out
}


# Covariance structures of lme4 (reformulas::findReTrmClasses(), not exported)
# and the glmmTMB structures that are missing in the default of splitForm()
.test_random_specials <- c(
  "diag",
  "us",
  "cs",
  "ar1",
  "ou",
  "exp",
  "gau",
  "mat",
  "toep",
  "rr",
  "homdiag",
  "s",
  "propto",
  "hetar1",
  "homcs",
  "homtoep",
  "equalto"
)


# Fixed effects formula, random effects terms and their labels.
# reformulas::splitForm() expands nested terms and keeps covariance structures,
# e.g. diag(x | g). lme4 fits double-bar terms as separate terms, so these are
# split first.
.test_random_terms <- function(x) {
  f <- stats::formula(x)
  env <- environment(f)
  if (!inherits(x, "glmmTMB")) {
    f <- reformulas::expandDoubleVerts(f)
  }
  sf <- reformulas::splitForm(f, specials = .test_random_specials)
  # splitForm() also drops fixed effects terms that are named like a
  # covariance structure, e.g. exp(x), so the fixed effects come from nobars()
  fixed <- reformulas::nobars(f)
  if (!inherits(fixed, "formula")) {
    # nobars() returns the bare response if no fixed effects term is left and
    # the response is a call, e.g. for log(y) ~ (1 | g)
    attributes(fixed) <- NULL
    fixed <- eval(call("~", fixed, 1))
  }
  environment(fixed) <- env
  # smooth terms, e.g. s(x), are part of the fixed effects formula
  keep <- which(sf$reTrmClasses != "s")
  re_terms <- lapply(keep, function(i) {
    bar <- sf$reTrmFormulas[[i]]
    if (identical(sf$reTrmClasses[i], "us")) {
      return(call("(", bar))
    }
    # e.g. diag(x | g) or rr(x | g, d = 2)
    add_args <- as.list(sf$reTrmAddArgs[[i]])
    as.call(c(add_args[1], list(bar), add_args[-1]))
  })
  list(
    fixed = fixed,
    terms = re_terms,
    labels = vapply(re_terms, insight::safe_deparse, character(1))
  )
}


# Refit the model with a new formula and other arguments, e.g. REML = FALSE.
# The formula is set in the call, because update.formula() rewrites
# `y ~ 0 + (1 | g)` without a random term to a model with an intercept. The
# call is evaluated in the environment of the model formula first, which holds
# the data if the model was fitted inside a function. Then, update() of the
# model is the fallback, which also looks in the first frame and the calling
# frame. Returns NULL if the model cannot be refitted.
.test_random_update <- function(x, formula = NULL, ...) {
  if (isS4(x)) {
    model_call <- x@call
  } else {
    model_call <- x$call
  }
  if (!is.null(formula)) {
    model_call$formula <- formula
  }
  extra <- list(...)
  for (i in names(extra)) {
    model_call[[i]] <- extra[[i]]
  }
  if (.is_glmer_nb(x)) {
    # glmer.nb() stores a glmer() call with theta fixed at its estimate, so
    # glmer.nb() estimates theta again for the reduced model
    model_call[[1]] <- quote(lme4::glmer.nb)
    model_call$family <- NULL
  }
  out <- .safe(suppressWarnings(eval(model_call, envir = environment(stats::formula(x)))))
  if (is.null(out)) {
    x_new <- x
    if (isS4(x_new)) {
      x_new@call <- model_call
    } else {
      x_new$call <- model_call
    }
    out <- .safe(suppressWarnings(stats::update(x_new, evaluate = TRUE)))
  }
  out
}


# glmer.nb() sets the attribute "nevals", glmer() with a fixed-theta family
# does not
.is_glmer_nb <- function(x) {
  inherits(x, "glmerMod") &&
    startsWith(stats::family(x)$family, "Negative Binomial") &&
    !is.null(attr(x, "nevals"))
}


# glmer() with a fixed-theta negative binomial family
.is_fixed_theta_nb <- function(x) {
  inherits(x, "glmerMod") &&
    startsWith(stats::family(x)$family, "Negative Binomial") &&
    !.is_glmer_nb(x)
}


# Formula with the fixed effects and the given random effects terms
.test_random_formula <- function(fixed, terms) {
  rhs <- Reduce(function(lhs, term) call("+", lhs, term), terms, fixed[[3]])
  out <- eval(call("~", fixed[[2]], rhs))
  environment(out) <- environment(fixed)
  out
}


# Model without any random effect, used if the last term is dropped. lme4
# models are refitted from the response, the fixed effects design matrix, the
# prior weights and the offset of the full model, so no data is needed.
.test_random_fixed <- function(x, fixed) {
  if (inherits(x, "glmmTMB")) {
    return(.test_random_update(x, fixed))
  }
  y <- lme4::getME(x, "y")
  mm <- lme4::getME(x, "X")
  # weights() pads the rows that na.exclude removed with NA
  w <- stats::weights(x)
  w <- w[!is.na(w)]
  off <- lme4::getME(x, "offset")
  # an empty design matrix, e.g. y ~ 0 + (1 | g), is not accepted by lm()
  if (ncol(mm) == 0) {
    f <- y ~ 0 + offset(off)
  } else {
    f <- y ~ 0 + mm + offset(off)
  }
  if (!inherits(x, "glmerMod")) {
    return(stats::lm(f, weights = w))
  }
  n <- x@resp$n
  if (any(n != 1)) {
    # binomial response with cbind(), where weights() includes the number of
    # trials: fit the counts and divide the weights by the number of trials
    f[[2]] <- quote(cbind(y * n, (1 - y) * n))
    # rows without trials have a weight of zero
    w <- ifelse(n > 0, w / n, 0)
  }
  if (.is_glmer_nb(x)) {
    # theta is estimated again, see .test_random_update()
    insight::check_if_installed("MASS")
    return(MASS::glm.nb(
      f,
      weights = w,
      init.theta = lme4::getME(x, "glmer.nb.theta")
    ))
  }
  stats::glm(f, family = stats::family(x), weights = w)
}


#' @export
print.test_random <- function(x, digits = 3, ...) {
  out <- as.data.frame(x)
  out$LogLik_full <- NULL
  out$LogLik_reduced <- NULL

  caption <- c("# Tests of random effects", "blue")
  footer <- "\nLikelihood ratio tests against the model without the term.\n`p_boundary` accounts for the null variance being on the boundary."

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
print_html.test_random <- function(x, digits = 3, ...) {
  out <- as.data.frame(x)
  out$LogLik_full <- NULL
  out$LogLik_reduced <- NULL

  caption <- "Tests of random effects"
  footer <- "Likelihood ratio tests against the model without the term.<br>`p_boundary` accounts for the null variance being on the boundary."

  insight::export_table(
    insight::format_table(out, digits = digits, ...),
    caption = caption,
    footer = footer,
    format = .check_format_backend(...),
    ...
  )
}


#' @export
print_md.test_random <- function(x, digits = 3, ...) {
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
