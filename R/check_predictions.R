#' @title Posterior predictive checks
#' @name check_predictions
#'
#' @description Posterior predictive checks mean "simulating replicated data
#'   under the fitted model and then comparing these to the observed data"
#'   (_Gelman and Hill, 2007, p. 158_). Posterior predictive checks
#'   can be used to "look for systematic discrepancies between real and
#'   simulated data" (_Gelman et al. 2014, p. 169_).
#'
#'   **performance** provides posterior predictive check methods for a variety
#'   of frequentist models (e.g., `lm`, `merMod`, `glmmTMB`, ...). For Bayesian
#'   models, posterior predictions are computed with
#'   `modelbased::estimate_prediction()` and plotted with the same machinery as
#'   for other supported models.
#'
#'   If `check_predictions()` doesn't work as expected, try setting
#'   `verbose = TRUE` to get hints about possible problems.
#'
#' @param model A statistical model.
#' @param iterations The number of draws to simulate/bootstrap.
#' @param check_range Logical, if `TRUE`, includes a plot with the minimum
#'   value of the original response against the minimum values of the replicated
#'   responses, and the same for the maximum value. This plot helps judging whether
#'   the variation in the original data is captured by the model or not
#'   (_Gelman et al. 2020, pp.163_). The minimum and maximum values of `y` should
#'   be inside the range of the related minimum and maximum values of `yrep`.
#' @param re_formula Formula containing group-level effects (random effects) to
#'   be considered in the simulated data. If `NULL` (default), condition
#'   on all random effects. If `NA` or `~0`, condition on no random
#'   effects. See `simulate()` in **lme4**. For `lme` models (**nlme**), only
#'   `NULL`, `NA` and `~0` are supported.
#' @param bandwidth A character string indicating the smoothing bandwidth to
#'   be used. Unlike `stats::density()`, which used `"nrd0"` as default, the
#'   default used here is `"nrd"` (which seems to give more plausible results
#'   for non-Gaussian models). When problems with plotting occur, try to change
#'   to a different value.
#' @param type Plot type for the posterior predictive checks plot. Can be `"density"`,
#' `"discrete_dots"`, `"discrete_interval"` or `"discrete_both"` (the `discrete_*`
#' options are appropriate for models with discrete - binary, integer or ordinal
#' etc. - outcomes).
#' @param x_limits An integer vector of length two specifying the x-axis limits
#' for the plot. Use this to zoom in on a specific region of interest,
#' especially if the response variable has a large range.
#' @param verbose Toggle warnings.
#' @param ... Additional arguments passed on to downstream functions. For
#' frequentist models, these are forwarded to `simulate()`; for Bayesian models
#' (e.g., `stanreg`, `brmsfit`), they are forwarded to
#' `modelbased::estimate_prediction()`.
#' @param object Deprecated, please use `model` instead.
#'
#' @return A data frame of simulated responses and the original response vector.
#'
#' @seealso [`simulate_residuals()`] and [`check_residuals()`]. See also
#' [`see::print.see_performance_pp_check()`] for options to customize the plot.
#'
#' @details An example how posterior predictive checks can also be used for model
#'   comparison is Figure 6 from _Gabry et al. 2019, Figure 6_.
#'
#'   \if{html}{\cr \figure{pp_check.png}{options: style="width: 25\%;" alt="Posterior Predictive Check"} \cr}
#'   The model shown in the right panel (b) can simulate new data that are more
#'   similar to the observed outcome than the model in the left panel (a). Thus,
#'   model (b) is likely to be preferred over model (a).
#'
#'   For multivariate **brms** models (models with more than one response), use
#'   the `response` argument to name one response, for example
#'   `check_predictions(model, response = "y1")`. If `response` is missing or
#'   does not name one response, `check_predictions()` gives an error that
#'   lists the names of the responses.
#'
#' @note Every model object that has a `simulate()`-method should work with
#' `check_predictions()`. For models of class `nls`, which have no `simulate()`
#' method, responses are drawn from a normal distribution with the fitted values
#' as mean and the residual standard deviation as standard deviation. These
#' draws do not include the uncertainty of the parameter estimates. On R 3.6.0 and higher, if **bayesplot** (or a
#' package that imports **bayesplot** such as **rstanarm** or **brms**)
#' is loaded, `pp_check()` is also available as an alias for `check_predictions()`.
#'
#' Models of class `multinom` (**nnet**) and `bracl` (**brglm2**) have no
#' `simulate()`-method. For these models, one category per observation is drawn
#' from the fitted class probabilities.
#'
#' If `check_predictions()` doesn't work as expected, try setting `verbose = TRUE`
#' to get hints about possible problems.
#'
#' @family functions to check model assumptions and and assess model quality
#'
#' @references
#' - Gabry, J., Simpson, D., Vehtari, A., Betancourt, M., and Gelman, A. (2019).
#'   Visualization in Bayesian workflow. Journal of the Royal Statistical Society:
#'   Series A (Statistics in Society), 182(2), 389–402. https://doi.org/10.1111/rssa.12378
#'
#' - Gelman, A., and Hill, J. (2007). Data analysis using regression and
#'   multilevel/hierarchical models. Cambridge; New York: Cambridge University Press.
#'
#' - Gelman, A., Carlin, J. B., Stern, H. S., Dunson, D. B., Vehtari, A., and
#'   Rubin, D. B. (2014). Bayesian data analysis. (Third edition). CRC Press.
#'
#' - Gelman, A., Hill, J., and Vehtari, A. (2020). Regression and Other Stories.
#'   Cambridge University Press.
#'
#' @examplesIf insight::check_if_installed("see", minimum_version = "0.9.1", quietly = TRUE)
#' # linear model
#' model <- lm(mpg ~ disp, data = mtcars)
#' check_predictions(model)
#'
#' # discrete/integer outcome
#' set.seed(99)
#' d <- iris
#' d$skewed <- rpois(150, 1)
#' model <- glm(
#'   skewed ~ Species + Petal.Length + Petal.Width,
#'   family = poisson(),
#'   data = d
#' )
#' check_predictions(model, type = "discrete_both")
#'
#' @export
check_predictions <- function(model = NULL, ...) {
  UseMethod("check_predictions")
}

#' @rdname check_predictions
#' @export
check_predictions.default <- function(
  model = NULL,
  iterations = 50,
  check_range = FALSE,
  re_formula = NULL,
  bandwidth = "nrd",
  type = "density",
  x_limits = NULL,
  verbose = TRUE,
  object = NULL,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(object) && is.null(model)) {
    insight::format_warning(
      "Argument `object` is deprecated; please use `model` instead."
    )
    model <- object
  }

  .is_model_valid(model)

  # check_predictions() can't handle exotic formula notation
  if (verbose) {
    insight::formula_ok(
      model,
      action = "error",
      prefix_msg = "Posterior predictive checks failed due to an incompatible model formula." # nolint
    )
  }

  # retrieve model information
  minfo <- insight::model_info(model, verbose = FALSE)

  # try to find sensible default for "type" argument
  suggest_dots <- (minfo$is_bernoulli ||
    minfo$is_count ||
    minfo$is_ordinal ||
    minfo$is_categorical ||
    minfo$is_multinomial) # nolint
  if (missing(type) && suggest_dots) {
    type <- "discrete_interval"
  }

  # args
  type <- insight::validate_argument(
    type,
    c("density", "discrete_dots", "discrete_interval", "discrete_both")
  )

  pp_check.lm(
    model,
    iterations = iterations,
    check_range = check_range,
    re_formula = re_formula,
    bandwidth = bandwidth,
    type = type,
    verbose = verbose,
    model_info = minfo,
    x_limits = x_limits,
    ...
  )
}


#' @export
check_predictions.stanreg <- function(
  model = NULL,
  iterations = 50,
  check_range = FALSE,
  re_formula = NULL,
  bandwidth = "nrd",
  type = "density",
  verbose = TRUE,
  object = NULL,
  response = NULL,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(object) && is.null(model)) {
    insight::format_warning(
      "Argument `object` is deprecated; please use `model` instead."
    )
    model <- object
  }

  # multivariate brms models need one response, see https://github.com/easystats/performance/issues/908
  resp <- .check_multivariate_resp(
    model,
    response,
    "check_predictions",
    dot_names = names(match.call(expand.dots = FALSE)$...)
  )

  # retrieve model information
  if (is.null(resp)) {
    minfo <- insight::model_info(model, verbose = FALSE)
  } else {
    minfo <- insight::model_info(model, response = resp, verbose = FALSE)
  }

  # try to find sensible default for "type" argument
  suggest_dots <- (minfo$is_bernoulli ||
    minfo$is_count ||
    minfo$is_ordinal ||
    minfo$is_categorical ||
    minfo$is_multinomial) # nolint
  if (missing(type) && suggest_dots) {
    type <- "discrete_interval"
  }

  # args
  type <- insight::validate_argument(
    type,
    c("density", "discrete_dots", "discrete_interval", "discrete_both")
  )

  insight::check_if_installed(
    "modelbased",
    "to create posterior predictive checks for Bayesian models"
  )

  if (is.null(resp)) {
    out <- modelbased::estimate_prediction(
      model,
      iterations = iterations,
      keep_iterations = TRUE,
      re_formula = re_formula,
      verbose = verbose,
      ...
    )
  } else {
    out <- modelbased::estimate_prediction(
      model,
      iterations = iterations,
      keep_iterations = TRUE,
      re_formula = re_formula,
      verbose = verbose,
      resp = resp,
      ...
    )
  }

  # Wiener / RT-choice models predict two components; check the RTs
  is_rt_model <- isTRUE(minfo$is_wiener) || isTRUE(minfo$is_rtchoice)
  if (is_rt_model && "Component" %in% colnames(out)) {
    out <- out[out$Component == "rt", , drop = FALSE]
  }

  iter_columns <- startsWith(colnames(out), "iter_")
  if (!any(iter_columns)) {
    insight::format_error(
      "Could not retrieve posterior predictive draws for the Bayesian model."
    )
  }

  out <- as.data.frame(out[iter_columns])
  colnames(out) <- sub("^iter_", "sim_", colnames(out))

  if (is.null(resp)) {
    resp_string <- insight::find_terms(model)$response
  } else {
    resp_string <- insight::find_terms(model)[[resp]]$response
  }

  # for a known transformation, such as `log(y)`, simulations and response are
  # shown on the scale of `y`, otherwise on the scale of the model
  response <- .model_response(model)
  trans <- .response_transformation(resp_string)
  if (!is.null(trans)) {
    out[] <- lapply(out, trans$inverse)
    # for several responses, this is a data frame with the variables
    if (!is.data.frame(response)) {
      response <- trans$inverse(response)
    }
  }

  if (is.data.frame(response)) {
    if (!is.null(resp)) {
      # the first response term is the outcome, e.g. "y" for "y | trials(n)"
      response <- response[[insight::clean_names(resp_string)[1]]]
    } else if (is_rt_model) {
      response <- response[[insight::find_response(model)[1]]]
    } else {
      response <- eval(
        str2lang(insight::find_response(model)),
        envir = response
      )
    }
  }
  out$y <- response

  attr(out, "check_range") <- check_range
  attr(out, "response_name") <- resp_string
  attr(out, "bandwidth") <- bandwidth
  attr(out, "model_info") <- minfo
  attr(out, "type") <- type
  class(out) <- c("performance_pp_check", "see_performance_pp_check", class(out))
  out
}

#' @export
check_predictions.brmsfit <- check_predictions.stanreg


#' @export
check_predictions.ulam <- function(
  model = NULL,
  iterations = 50,
  check_range = FALSE,
  bandwidth = "nrd",
  type = "density",
  verbose = TRUE,
  response = NULL,
  ...
) {
  insight::check_if_installed(
    "rethinking",
    "to create posterior predictive checks for models from `rethinking::ulam()`"
  )
  .check_ulam_link(model)
  minfo <- insight::model_info(model, verbose = FALSE)

  # try to find sensible default for "type" argument
  suggest_dots <- minfo$is_bernoulli ||
    minfo$is_count ||
    minfo$is_ordinal ||
    minfo$is_categorical ||
    minfo$is_multinomial
  if (missing(type) && suggest_dots) {
    type <- "discrete_interval"
  }
  type <- insight::validate_argument(
    type,
    c("density", "discrete_dots", "discrete_interval", "discrete_both")
  )

  # `rethinking::sim()` simulates the outcome of the first likelihood of the
  # model, with one row per posterior draw. For `ulam` models, it ignores `n`
  # (rmcelreath/rethinking#339) and uses as many draws as `post` has, so we
  # pass a random subset of draws.
  sim <- get("sim", envir = asNamespace("rethinking"))
  post <- .ulam_posterior(model)
  n_draws <- NROW(post[[1]])
  if (n_draws < 2L) {
    insight::format_error(
      "Posterior predictive checks need at least two posterior draws."
    )
  }
  draws <- sort(sample.int(n_draws, min(iterations, n_draws)))
  # for a single draw, `rethinking::link()` drops the dimension of the draws
  # and `rethinking::sim()` fails, so we simulate one more draw and drop it
  sim_draws <- draws
  if (length(draws) == 1L) {
    sim_draws <- c(draws, draws %% n_draws + 1L)
  }
  post <- lapply(post, .subset_draws, draws = sim_draws)
  sims <- sim(model, post = post, ...)
  out <- as.data.frame(t(sims[seq_along(draws), , drop = FALSE]))
  colnames(out) <- paste0("sim_", seq_len(ncol(out)))
  out$y <- insight::get_response(model)

  attr(out, "check_range") <- check_range
  attr(out, "response_name") <- insight::find_response(model)
  attr(out, "bandwidth") <- bandwidth
  attr(out, "model_info") <- minfo
  attr(out, "type") <- type
  class(out) <- c("performance_pp_check", "see_performance_pp_check", class(out))
  out
}


# `rethinking::sim()` uses `rethinking::link()`, which fails for models without
# a linear model, e.g. `y ~ dnorm(mu, sigma)` with a prior for `mu`
.check_ulam_link <- function(model) {
  if (!length(model@formula_parsed$link_funcs)) {
    insight::format_error(
      paste(
        "Posterior predictive checks need a linear model in the formula list",
        "of `rethinking::ulam()`, for example `mu <- a` with a prior for `a`."
      ),
      "`rethinking::sim()` cannot simulate the outcome of models without a linear model."
    )
  }
}


# posterior draws in the format of `rethinking::extract.samples()`: a list with
# one array per variable, with the draws in the first dimension
.ulam_posterior <- function(model) {
  fit <- attr(model, "cstanfit")
  if (is.null(fit)) {
    # rstan fits, for which `extract.samples()` calls `rstan::extract()`
    extract_samples <- get("extract.samples", envir = asNamespace("rethinking"))
    return(extract_samples(model))
  }
  # cmdstanr fits. `extract.samples()` calls functions from *posterior* that it
  # does not import, so it fails unless *posterior* is attached.
  insight::check_if_installed("posterior")
  variables <- setdiff(
    fit$metadata()$stan_variables,
    c("lp__", "log_lik", "dev")
  )
  draws <- posterior::as_draws_rvars(fit$draws(variables = variables))
  lapply(draws, posterior::draws_of)
}


# select posterior draws, i.e. elements of the first dimension, of a vector,
# matrix or array
.subset_draws <- function(x, draws) {
  if (is.null(dim(x))) {
    return(x[draws])
  }
  other_dims <- rep(list(TRUE), length(dim(x)) - 1)
  do.call(`[`, c(list(x, draws), other_dims, list(drop = FALSE)))
}


#' @export
check_predictions.BFBayesFactor <- function(
  model = NULL,
  iterations = 50,
  check_range = FALSE,
  re_formula = NULL,
  bandwidth = "nrd",
  verbose = TRUE,
  object = NULL,
  ...
) {
  ## TODO remove deprecation warning later
  if (!is.null(object) && is.null(model)) {
    insight::format_warning(
      "Argument `object` is deprecated; please use `model` instead."
    )
    model <- object
  }

  everything_we_need <- .get_bfbf_predictions(model, iterations = iterations)

  y <- everything_we_need[["y"]]
  sig <- everything_we_need[["sigma"]]
  if (isTRUE(is.na(re_formula))) {
    yy <- everything_we_need[["y_pred_marginal"]]
  } else {
    if (!is.null(re_formula)) {
      insight::format_warning("`re_formula` can only be `NULL` or `NA`.")
    }
    yy <- everything_we_need[["y_pred"]]
  }

  yrep <- apply(yy, 2, function(mu) stats::rnorm(length(mu), mu, sig))
  yrep <- t(yrep)

  out <- as.data.frame(yrep)
  colnames(out) <- paste0("sim_", seq_len(ncol(out)))
  out$y <- y
  attr(out, "bandwidth") <- bandwidth
  attr(out, "check_range") <- check_range
  class(out) <- c("performance_pp_check", "see_performance_pp_check", class(out))
  out
}

pp_check.BFBayesFactor <- check_predictions.BFBayesFactor


# `parsnip` model fits wrap the underlying model in `$fit`
#' @export
check_predictions.model_fit <- function(model = NULL, ...) {
  check_predictions(model$fit, ...)
}


# nls has no `simulate()` method. As for Bayes factor models, responses are
# drawn from N(fitted, sigma^2), conditional on the estimated parameters.
.simulate_nls <- function(object, iterations) {
  mu <- as.numeric(stats::fitted(object))
  sigma_hat <- as.numeric(insight::get_sigma(object))
  sims <- replicate(iterations, stats::rnorm(length(mu), mu, sigma_hat))
  out <- as.data.frame(sims)
  colnames(out) <- paste0("sim_", seq_len(iterations))
  out
}


# pp-check functions -------------------------------------

# Simulate responses for models without a `simulate()` method, but with
# fitted class probabilities (`nnet::multinom()`, `brglm2::bracl()`). One
# category is drawn per observation from its fitted probabilities. Returns a
# data frame of factors with the levels of the observed response.
.simulate_categories <- function(model, iterations = 50) {
  probs <- .safe(stats::predict(model, type = "probs"))
  response <- insight::get_response(model)
  if (is.null(probs) || !is.factor(response)) {
    return(NULL)
  }
  response_levels <- levels(response)
  # binary models return the probability of the second level only
  if (!is.matrix(probs)) {
    probs <- cbind(1 - probs, probs)
  }
  if (ncol(probs) != length(response_levels) || nrow(probs) != length(response)) {
    return(NULL)
  }
  cum_probs <- t(apply(probs, 1, cumsum))
  n_obs <- nrow(probs)
  out <- lapply(seq_len(iterations), function(i) {
    # inverse CDF sampling, the min() guards against rounding at 1
    idx <- 1 + rowSums(stats::runif(n_obs) > cum_probs)
    factor(response_levels[pmin(idx, length(response_levels))], levels = response_levels)
  })
  out <- as.data.frame(out)
  colnames(out) <- paste0("sim_", seq_len(iterations))
  out
}


pp_check.lm <- function(
  object,
  iterations = 50,
  check_range = FALSE,
  re_formula = NULL,
  bandwidth = "nrd",
  type = "density",
  verbose = TRUE,
  model_info = NULL,
  x_limits = NULL,
  ...
) {
  # we need the formula and the response values to check for matrix responses
  # or proportions in binomial models
  model_response <- insight::find_response(object, combine = TRUE)
  response_values <- .model_response(object)

  # if we have a matrix-response, continue here...
  if (grepl("^cbind\\((.*)\\)", model_response) || is.matrix(response_values)) {
    return(pp_check.glm(
      object,
      iterations,
      check_range,
      re_formula,
      bandwidth,
      type,
      verbose,
      model_info,
      x_limits,
      ...
    ))
  }

  # else, proceed as usual. `nlme::simulate.lme()` returns log-likelihoods of
  # refitted models, not responses, so lme models use their own simulation.
  # multinom and bracl models have no `simulate()` method, so we draw
  # categories from the fitted class probabilities
  if (inherits(object, "lme")) {
    out <- .simulate_lme(object, nsim = iterations, re_formula = re_formula, ...)
  } else if (inherits(object, c("multinom", "brmultinom"))) {
    out <- .simulate_categories(object, iterations)
  } else {
    out <- .safe(stats::simulate(object, nsim = iterations, re.form = re_formula, ...))
  }

  # if it fails, try insight methods
  if (is.null(out)) {
    out <- .safe({
      sims <- insight::get_simulated(
        object,
        iterations = iterations,
        re.form = re_formula,
        ...
      )
      # get_simulated returns "iter_" columms, so we rename here
      colnames(sims) <- gsub("^iter_(\\d+)", "sim_\\1", colnames(sims))
      sims
    })
  }

  # nls has no `simulate()` method
  if (is.null(out) && inherits(object, "nls")) {
    out <- .simulate_nls(object, iterations)
  }

  # some models (e.g. sdmTMB) return a matrix from `simulate()`
  if (is.matrix(out)) {
    out <- as.data.frame(out)
    colnames(out) <- paste0("sim_", seq_len(ncol(out)))
  }

  # validation check, for mixed models, where re.form = NULL (default) might fail
  out <- .check_re_formula(out, object, iterations, re_formula, verbose, ...)

  # save information about model
  if (is.null(model_info)) {
    minfo <- insight::model_info(object)
  } else {
    minfo <- model_info
  }

  # glmmTMB returns column matrix for bernoulli
  if (inherits(object, "glmmTMB") && minfo$is_binomial && !is.null(out)) {
    # check if we have a response defined as proportions. in that case, we
    # have to handle the results from `simulate()` differently. We have a
    # proportion response if the formula contains a `/` in the response,
    # or if the response is a non-integer numeric vector between 0 and 1.
    proportion_response <- grepl("/", model_response, fixed = TRUE) ||
      (!is.null(response_values) && !all(.is_integer(response_values)))

    out <- as.data.frame(lapply(out, function(i) {
      if (is.matrix(i)) {
        # do we have a response defined as proportions?
        if (proportion_response) {
          # if so, calculate the proportions
          i <- i[, 1] / rowSums(i, na.rm = TRUE)
        } else {
          # if not, we just take the first column
          i <- i[, 1]
        }
      }
      # and return as a vector
      as.vector(i)
    }))
  }

  if (is.null(out)) {
    insight::format_error(sprintf(
      "Could not simulate responses. Maybe there is no `simulate()` for objects of class `%s`?",
      class(object)[1]
    ))
  }

  # for a known transformation, such as `log(y)`, simulations and response are
  # shown on the scale of `y`, otherwise on the scale of the model
  response <- .model_response(object)
  resp_string <- insight::find_terms(object)$response
  trans <- .response_transformation(resp_string)
  if (!is.null(trans)) {
    out[] <- lapply(out, trans$inverse)
    response <- trans$inverse(response)
  }

  # sanity check - do we have a ratio or similar?
  if (is.data.frame(response)) {
    # get response data, evaluate formula
    response <- eval(
      str2lang(insight::find_response(object)),
      envir = insight::get_response(object)
    )
  }

  out$y <- response

  attr(out, "check_range") <- check_range
  attr(out, "response_name") <- resp_string
  attr(out, "bandwidth") <- bandwidth
  attr(out, "model_info") <- minfo
  attr(out, "type") <- type
  attr(out, "x_limits") <- x_limits

  class(out) <- c("performance_pp_check", "see_performance_pp_check", class(out))
  out
}


pp_check.glm <- function(
  object,
  iterations = 50,
  check_range = FALSE,
  re_formula = NULL,
  bandwidth = "nrd",
  type = "density",
  verbose = TRUE,
  model_info = NULL,
  x_limits = NULL,
  ...
) {
  # we need the formula and the response values to check for matrix responses
  # or proportions in binomial models
  model_response <- insight::find_response(object, combine = TRUE)
  response_values <- .model_response(object)

  # if we have no matrix-response, continue here...
  if (!grepl("^cbind\\((.*)\\)", model_response) && !is.matrix(response_values)) {
    return(pp_check.lm(
      object,
      iterations,
      check_range,
      re_formula,
      bandwidth,
      type,
      verbose,
      model_info,
      x_limits,
      ...
    ))
  }

  # else, process matrix response. for matrix response models, we compute
  # the ratio of successes and failures, because the plot cannot handle
  # matrix columns with separate success/failures in simulations.

  out <- tryCatch(
    {
      matrix_sim <- stats::simulate(
        object,
        nsim = iterations,
        re.form = re_formula,
        ...
      )
      as.data.frame(sapply(
        matrix_sim,
        function(i) i[, 1] / rowSums(i, na.rm = TRUE),
        simplify = TRUE
      ))
    },
    error = function(e) {
      NULL
    }
  )

  # validation check, for mixed models, where re.form = NULL (default) might fail
  out <- .check_re_formula(
    out,
    object,
    iterations,
    re_formula,
    verbose,
    as_proportion = TRUE,
    ...
  )

  if (is.null(out)) {
    insight::format_error(sprintf(
      "Could not simulate responses. Maybe there is no `simulate()` for objects of class `%s`?",
      class(object)[1]
    ))
  }

  # get response data, and response term
  response <- .safe(
    eval(
      str2lang(insight::find_response(object)),
      envir = insight::get_response(object)
    ),
    insight::get_response(object)
  )
  resp_string <- insight::find_terms(object)$response

  out$y <- response[, 1] / rowSums(response, na.rm = TRUE)

  # safe information about model
  if (is.null(model_info)) {
    minfo <- insight::model_info(object)
  } else {
    minfo <- model_info
  }

  attr(out, "check_range") <- check_range
  attr(out, "response_name") <- resp_string
  attr(out, "bandwidth") <- bandwidth
  attr(out, "model_info") <- minfo
  attr(out, "type") <- type
  attr(out, "x_limits") <- x_limits

  class(out) <- c(
    "performance_pp_check",
    "see_performance_pp_check",
    class(out)
  )
  out
}


# styler: off
pp_check.glmmTMB <-
  pp_check.glm.nb <-
    pp_check.lme <-
      pp_check.merMod <-
        pp_check.MixMod <-
          pp_check.mle2 <-
            pp_check.negbin <-
              pp_check.polr <-
                pp_check.rma <-
                  pp_check.vlm <-
                    pp_check.wbm <-
                      pp_check.lm
# styler: on

#' @rawNamespace
#' S3method(bayesplot::pp_check, lm)
#' S3method(bayesplot::pp_check, glm)
#' S3method(bayesplot::pp_check, glmmTMB)
#' S3method(bayesplot::pp_check, glm.nb)
#' S3method(bayesplot::pp_check, merMod)
#' S3method(bayesplot::pp_check, MixMod)
#' S3method(bayesplot::pp_check, mle2)
#' S3method(bayesplot::pp_check, negbin)
#' S3method(bayesplot::pp_check, polr)
#' S3method(bayesplot::pp_check, rma)
#' S3method(bayesplot::pp_check, vlm)
#' S3method(bayesplot::pp_check, wbm)
#' S3method(bayesplot::pp_check, BFBayesFactor)

# methods -----------------------

#' @export
print.performance_pp_check <- function(x, verbose = TRUE, ...) {
  original <- x$y
  replicated <- x[which(names(x) != "y")]

  if (isTRUE(verbose)) {
    if (is.numeric(original)) {
      if (min(replicated, na.rm = TRUE) > min(original, na.rm = TRUE)) {
        insight::print_color(
          insight::format_message(
            "Warning: Minimum value of original data is not included in the replicated data.",
            "Model may not capture the variation of the data."
          ),
          "red"
        )
      }

      if (max(replicated, na.rm = TRUE) < max(original, na.rm = TRUE)) {
        insight::print_color(
          insight::format_message(
            "Warning: Maximum value of original data is not included in the replicated data.",
            "Model may not capture the variation of the data."
          ),
          "red"
        )
      }
    } else {
      missing_levs <- setdiff(original, unlist(replicated))
      if (length(missing_levs)) {
        insight::print_color(
          insight::format_message(
            paste0(
              "Warning: Level",
              ifelse(length(missing_levs) == 1, " ", "s "),
              paste0("'", missing_levs, "'", collapse = ", "),
              " from original data is not included in the replicated data."
            ),
            "Model may not capture the variation of the data."
          ),
          "red"
        )
      }
    }
  }

  if (requireNamespace("see", quietly = TRUE)) {
    NextMethod()
  }
  invisible(x)
}


#' @export
plot.performance_pp_check <- function(x, ...) {
  insight::check_if_installed("see", "to plot posterior predictive checks")

  NextMethod()
}


# helper --------------------

# Simulate responses from a `nlme::lme()` model. Follows the parametric
# simulation in `nlme::simulate.lme()` (https://stats.stackexchange.com/a/28627):
# y = X * beta + Z * b + e, with b drawn from N(0, sigma^2 * D) for each
# grouping level and e drawn from N(0, sigma^2). Models with `correlation` or
# `weights` structures are not supported, as in `nlme::simulate.lme()`. `seed`
# is handled as in `stats::simulate()`.
.simulate_lme <- function(model, nsim = 50, re_formula = NULL, seed = NULL, ...) {
  unsupported <- c(
    "`correlation`" = !is.null(model$modelStruct$corStruct),
    "`weights` (variance function)" = !is.null(model$modelStruct$varStruct)
  )
  if (any(unsupported)) {
    insight::format_error(paste0(
      "`check_predictions()` does not support `lme` models with ",
      toString(names(unsupported)[unsupported]),
      " structures."
    ))
  }
  if (!is.null(seed)) {
    if (!exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      stats::runif(1)
    }
    old_seed <- get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    on.exit(assign(".Random.seed", old_seed, envir = .GlobalEnv))
    set.seed(seed)
  }
  # random effects are either all drawn (NULL) or all dropped (NA, ~0)
  if (is.null(re_formula)) {
    use_re <- TRUE
  } else if (
    isTRUE(is.na(re_formula)) ||
      (inherits(re_formula, "formula") &&
        identical(deparse(re_formula[[length(re_formula)]]), "0"))
  ) {
    use_re <- FALSE
  } else {
    insight::format_error(
      "For `lme` models, `re_formula` must be `NULL` (all random effects), `NA` or `~0` (no random effects)."
    )
  }

  fixed <- as.numeric(stats::predict(model, level = 0))
  n <- length(fixed)
  sig <- model$sigma
  sims <- matrix(fixed, nrow = n, ncol = nsim) +
    matrix(stats::rnorm(n * nsim, sd = sig), nrow = n, ncol = nsim)

  if (use_re) {
    re_struct <- model$modelStruct$reStruct
    dat <- nlme::getData(model)
    groups <- model$groups
    if (nrow(dat) != nrow(groups)) {
      dat <- dat[-model$na.action, , drop = FALSE]
    }
    for (nm in names(re_struct)) {
      z <- stats::model.matrix(
        stats::formula(re_struct[[nm]]),
        data = dat,
        contrasts.arg = model$contrasts
      )
      # covariance matrix of the random effects, Sigma = sigma^2 * D
      eig <- eigen(sig^2 * as.matrix(re_struct[[nm]]), symmetric = TRUE)
      root <- eig$vectors %*% diag(sqrt(pmax(eig$values, 0)), nrow = length(eig$values))
      grp <- as.integer(factor(groups[[nm]]))
      n_grp <- max(grp)
      for (i in seq_len(nsim)) {
        b <- matrix(stats::rnorm(n_grp * ncol(z)), n_grp) %*% t(root)
        sims[, i] <- sims[, i] + rowSums(z * b[grp, , drop = FALSE])
      }
    }
  }

  out <- as.data.frame(sims)
  colnames(out) <- paste0("sim_", seq_len(nsim))
  out
}


# Returns the functions for a known transformation of the response, such as
# `log(y)`, and `NULL` for responses such as `y`, `y / 10` or `status == 2`
.response_transformation <- function(resp_string) {
  if (
    length(resp_string) != 1 ||
      identical(insight::find_transformation(resp_string), "identity")
  ) {
    return(NULL)
  }
  insight::get_transformation(resp_string, verbose = FALSE)
}


.check_re_formula <- function(
  out,
  object,
  iterations,
  re_formula,
  verbose,
  as_proportion = FALSE,
  ...
) {
  # validation check, for mixed models, where re.form = NULL (default) might fail
  if (is.null(out) && insight::is_mixed_model(object) && !isTRUE(is.na(re_formula))) {
    if (verbose) {
      insight::format_alert(
        paste0(
          "Failed to compute posterior predictive checks with `re_formula=",
          deparse(re_formula),
          "`."
        ),
        "Trying again with `re_formula=NA` now."
      )
    }
    out <- .safe(stats::simulate(object, nsim = iterations, re.form = NA, ...))
    # if we have a matrix response, convert to proportions
    if (as_proportion) {
      out <- as.data.frame(sapply(
        out,
        function(i) i[, 1] / rowSums(i, na.rm = TRUE),
        simplify = TRUE
      ))
    }
  }
  out
}
