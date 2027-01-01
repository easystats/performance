# Samples of the variance components, used for the intervals of `icc()` and
# `r2_nakagawa()`. Returns a data frame with the columns "fixed", "random" and
# "residual", and one row per sample:
#
# - posterior draws for Bayesian models
# - parametric bootstrap for models from lme4 and glmmTMB
# - non-parametric bootstrap for all other models, or if `ci_method = "boot"`
.sample_variances <- function(
  model,
  vars,
  iterations,
  tolerance,
  ci_method = NULL,
  null_model = NULL,
  approximation = "lognormal",
  model_component = NULL,
  verbose = TRUE,
  ...
) {
  if (.is_stan_model(model)) {
    return(.posterior_variances(model, vars, null_model, approximation, verbose))
  }

  # variance components of a model that was fitted to one bootstrap sample
  components <- function(fit, tolerance, null_model = NULL) {
    out <- .compute_random_vars(
      fit,
      tolerance,
      null_model = null_model,
      approximation = approximation,
      model_component = model_component,
      verbose = isTRUE(getOption("easystats_errors", FALSE))
    )
    if (is.null(out) || all(is.na(out))) {
      return(c(NA_real_, NA_real_, NA_real_))
    }
    c(out$var.fixed, out$var.random, out$var.residual)
  }

  if (
    inherits(model, c("merMod", "lmerMod", "glmmTMB")) && !identical(ci_method, "boot")
  ) {
    if (!.needs_null_model(model, approximation)) {
      null_model <- NULL
    } else if (is.null(null_model)) {
      null_model <- insight::null_model(model, verbose = FALSE)
    }
    simulated_components <- function(fit) {
      # the null model also needs the simulated response of the bootstrap sample
      null_fit <- if (!is.null(null_model)) {
        .safe(lme4::refit(null_model, stats::model.frame(fit)[[1]]))
      }
      components(fit, tolerance = 1e-10, null_model = null_fit)
    }
    result <- .do_lme4_bootmer(model, simulated_components, iterations, dots = list(...))
  } else {
    insight::check_if_installed("boot")
    # the call is `lme.formula()`, which is only found if nlme is attached
    if (identical(class(model), "lme")) {
      model$call[[1]] <- quote(nlme::lme)
    }
    resampled_components <- function(data, indices) {
      data <- data[indices, ] # allows boot to select sample
      fit <- suppressWarnings(suppressMessages(stats::update(model, data = data)))
      components(fit, tolerance = tolerance)
    }
    result <- boot::boot(
      data = insight::get_data(model, verbose = FALSE),
      statistic = resampled_components,
      R = iterations,
      sim = "ordinary"
    )
  }
  stats::setNames(as.data.frame(result$t), c("fixed", "random", "residual"))
}


# equal-tailed interval of the samples, `NA` if there are no valid samples
.samples_ci <- function(x, ci) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) {
    return(data.frame(CI_low = NA_real_, CI_high = NA_real_))
  }
  as.data.frame(bayestestR::eti(x, ci = ci))[c("CI_low", "CI_high")]
}


# Does the distribution-specific variance depend on the mean of the null model?
.needs_null_model <- function(model, approximation = "lognormal") {
  info <- insight::model_info(model, response = 1, verbose = FALSE)
  on_link_scale <- identical(info$link_function, "identity") ||
    (inherits(model, "brmsfit") && identical(info$family, "lognormal"))
  is_constant <- (info$is_binomial || info$is_ordinal) &&
    !(info$is_betabinomial || identical(info$family, "beta_binomial")) &&
    !identical(approximation, "observation_level")
  !(on_link_scale || is_constant || info$family %in% c("Gamma", "gamma"))
}


.is_stan_model <- function(model) {
  inherits(model, c("brmsfit", "stanreg"))
}


# null model of Bayesian models, `NULL` if it is not needed. Refitting is slow,
# so a model without predictors is its own null model
.null_model_bayesian <- function(model, approximation) {
  if (!.is_stan_model(model) || !.needs_null_model(model, approximation)) {
    return(NULL)
  }
  if (is.null(insight::find_predictors(model, flatten = TRUE, verbose = FALSE))) {
    return(model)
  }
  insight::null_model(model, verbose = FALSE)
}


# Bayesian models ----------------------------------------------------------

# Draws of the variance components, with the definitions of
# `insight::get_variance()`
.posterior_variances <- function(model, vars, null_model, approximation, verbose) {
  random <- .posterior_variance_random(model)
  residual <- .posterior_variance_distribution(model, vars, null_model, approximation)
  if (is.null(residual)) {
    if (verbose) {
      insight::format_alert(sprintf(
        "Credible intervals are not available for models with `%s` family.",
        insight::model_info(model, response = 1, verbose = FALSE)$family
      ))
    }
    residual <- NA_real_
  }
  data.frame(
    fixed = .posterior_variance_fixed(model),
    random = random$groups,
    # the null model may have another number of draws
    residual = rep_len(residual, length(random$groups)) + random$observations
  )
}


# variance of the linear predictor, without random effects and offset
.posterior_variance_fixed <- function(model) {
  if (inherits(model, "brmsfit")) {
    linpred <- brms::posterior_linpred(model, re_formula = NA, offset = FALSE)
    rowSums((linpred - rowMeans(linpred))^2) / (ncol(linpred) - 1)
  } else {
    x <- insight::get_modelmatrix(model)
    coefs <- as.matrix(model)[, colnames(x), drop = FALSE]
    rowSums((coefs %*% stats::var(x)) * coefs)
  }
}


# Random effects variance, averaged over all observations (Johnson 2014). Terms
# with one group per observation are part of the residual variance.
.posterior_variance_random <- function(model) {
  x <- insight::get_modelmatrix(model)
  if (!"(Intercept)" %in% colnames(x)) {
    x <- cbind(`(Intercept)` = 1, x)
  }
  x_random <- .random_effects_modelmatrix(model, nrow(x))
  re_vcov <- .posterior_vcov_random(model)
  variances <- vapply(
    re_vcov,
    function(i) {
      # name of the intercept in brms
      columns <- sub("^Intercept$", "(Intercept)", i$columns)
      # `x` doesn't have random slopes that are not present as fixed effects
      if (all(columns %in% colnames(x_random))) {
        x <- x_random
      }
      valid <- columns %in% colnames(x)
      crossprods <- crossprod(x[, columns[valid], drop = FALSE]) / nrow(x)
      draws <- i$draws[, valid, valid, drop = FALSE]
      as.vector(matrix(draws, nrow = nrow(draws)) %*% as.vector(crossprods))
    },
    numeric(nrow(re_vcov[[1]]$draws))
  )
  is_observation <- vapply(re_vcov, function(i) i$n_levels == nrow(x), logical(1))
  # for linear models, `insight::get_variance()` drops this term
  is_linear <- insight::model_info(model, response = 1, verbose = FALSE)$is_linear
  list(
    groups = rowSums(variances[, !is_observation, drop = FALSE]),
    observations = rowSums(variances[, is_observation & !is_linear, drop = FALSE])
  )
}


# Model matrix of all random effects terms, as in `insight::get_variance()`
.random_effects_modelmatrix <- function(model, n) {
  random_formula <- insight::find_formula(model, verbose = FALSE)$random
  if (inherits(random_formula, "formula")) {
    random_formula <- list(random_formula)
  }
  model_data <- insight::get_data(model, verbose = FALSE)
  out <- lapply(random_formula, function(f) {
    # from `~ x | group` to `~ x`
    f[[2]] <- f[[2]][[2]]
    Z <- .safe(stats::model.matrix(f, data = model_data))
    if (!is.null(Z) && nrow(Z) == n) Z
  })
  do.call(cbind, insight::compact_list(out))
}


# Draws of the covariance matrices (an array of draws x columns x columns), and
# the number of groups, for each random effects term
.posterior_vcov_random <- function(model) {
  if (inherits(model, "brmsfit")) {
    varcorr <- brms::VarCorr(model, summary = FALSE)
    varcorr$residual__ <- NULL
    n_levels <- brms::ngrps(model)
    lapply(stats::setNames(nm = names(varcorr)), function(i) {
      out <- varcorr[[i]]$cov
      if (is.null(out)) {
        # random effects without correlations
        sds <- varcorr[[i]]$sd
        out <- array(0, c(nrow(sds), ncol(sds), ncol(sds)))
        for (j in seq_len(ncol(sds))) {
          out[, j, j] <- sds[, j]^2
        }
      }
      list(draws = out, columns = colnames(varcorr[[i]]$sd), n_levels = n_levels[[i]])
    })
  } else {
    # `Sigma[...]` has the lower triangle of each covariance matrix
    draws <- as.matrix(model)
    draws <- draws[, startsWith(colnames(draws), "Sigma["), drop = FALSE]
    re_terms <- model$glmod$reTrms
    n_levels <- vapply(re_terms$flist, nlevels, numeric(1))[attr(
      re_terms$flist,
      "assign"
    )]
    out <- vector("list", length(re_terms$cnms))
    last <- 0
    for (i in seq_along(out)) {
      columns <- re_terms$cnms[[i]]
      position <- matrix(0, length(columns), length(columns))
      lower <- lower.tri(position, diag = TRUE)
      position[lower] <- last + seq_len(sum(lower))
      last <- max(position)
      position <- pmax(position, t(position))
      out[[i]] <- list(
        draws = array(draws[, position], c(nrow(draws), dim(position))),
        columns = columns,
        n_levels = n_levels[[i]]
      )
    }
    out
  }
}


# Distribution-specific variance (Nakagawa et al. 2017), `NULL` for families
# that are not supported
.posterior_variance_distribution <- function(model, vars, null_model, approximation) {
  info <- insight::model_info(model, response = 1, verbose = FALSE)
  if (info$is_zero_inflated || info$is_hurdle) {
    return(NULL)
  }
  type <- paste(info$family, info$link_function)

  if (!.needs_null_model(model, approximation) && !info$family %in% c("Gamma", "gamma")) {
    if (info$is_binomial || info$is_ordinal) {
      # does not depend on the data
      return(vars$var.distribution)
    }
    multiplier <- switch(
      info$family,
      gaussian = ,
      skew_normal = ,
      lognormal = 1,
      student = {
        dof <- .posterior_draws(model, "nu")
        ifelse(dof > 2, dof / (dof - 2), Inf)
      }
    )
    return(if (!is.null(multiplier)) multiplier * .posterior_draws(model, "sigma")^2)
  }

  if (type == "beta logit") {
    # variance of the logit-transformed response
    mu <- rowMeans(stats::plogis(.posterior_null_linpred(null_model)))
    phi <- .posterior_draws(model, "phi")
    return(
      if (identical(approximation, "trigamma")) {
        trigamma(mu * phi) + trigamma((1 - mu) * phi)
      } else {
        1 / (mu * (1 - mu) * (1 + phi))
      }
    )
  }

  # squared coefficient of variation of the response
  cv2 <- switch(
    type,
    `poisson log` = 1 / .posterior_null_mean(null_model),
    `geometric log` = 1 / .posterior_null_mean(null_model) + 1,
    `neg_binomial_2 log` = 1 /
      .posterior_null_mean(null_model) +
      1 / .posterior_draws(model, "reciprocal_dispersion"),
    `negbinomial log` = 1 /
      .posterior_null_mean(null_model) +
      1 / .posterior_draws(model, "shape"),
    `gamma log` = ,
    `Gamma log` = 1 / .posterior_draws(model, "shape")
  )
  if (is.null(cv2)) {
    return(NULL)
  }
  switch(approximation, delta = cv2, trigamma = trigamma(1 / cv2), log1p(cv2))
}


# mean of the response in the null model for models with log link, averaged over
# observations with different offsets
.posterior_null_mean <- function(null_model) {
  linpred <- .posterior_null_linpred(null_model)
  rowMeans(exp(linpred + .posterior_variance_random(null_model)$groups / 2))
}


.posterior_null_linpred <- function(null_model) {
  if (inherits(null_model, "brmsfit")) {
    brms::posterior_linpred(null_model, re_formula = NA)
  } else {
    rstanarm::posterior_linpred(null_model, re.form = NA)
  }
}


# draws of a parameter of the response distribution. brms models have no draws
# with this name if the parameter has a formula or a fixed value
.posterior_draws <- function(model, parameter) {
  if (!inherits(model, "brmsfit")) {
    draws <- as.matrix(model)
    # rstanarm uses the name "(phi)" for the precision of beta models
    draws[, intersect(c(parameter, sprintf("(%s)", parameter)), colnames(draws))]
  } else if (parameter %in% brms::variables(model)) {
    as.vector(as.matrix(model, variable = parameter))
  } else {
    brms::posterior_epred(model, dpar = parameter, re_formula = NA)[, 1]
  }
}
