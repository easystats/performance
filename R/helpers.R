# small wrapper around this commonly used try-catch
.safe <- function(code, on_error = NULL) {
  if (isTRUE(getOption("easystats_errors", FALSE)) && is.null(on_error)) {
    code
  } else {
    tryCatch(code, error = function(e) on_error)
  }
}


# for multivariate brms models, `response` must name exactly one response. For
# other models, `response` is ignored and `NULL` is returned. `dot_names` are
# the names of the `...` arguments of the calling method.
# see https://github.com/easystats/performance/issues/908
.check_multivariate_resp <- function(model, response, fun, dot_names = NULL) {
  if (!inherits(model, "brmsfit") || !insight::is_multivariate(model)) {
    return(NULL)
  }
  # `resp` partially matches `response`, so it is only in `...` if both are given
  if ("resp" %in% dot_names) {
    insight::format_error(
      "Please use only the `response` argument to name the response, not `resp` as well."
    )
  }
  responses <- names(insight::find_formula(model, verbose = FALSE))
  if (
    !is.character(response) ||
      length(response) != 1 ||
      !response %in% responses
  ) {
    if (is.null(response)) {
      msg <- "Please use the `response` argument to name one of them"
    } else {
      msg <- "`response` must be the name of exactly one of them"
    }
    insight::format_error(
      paste0(
        "This model has more than one response. ",
        msg,
        ", e.g. `",
        fun,
        "(model, response = \"",
        responses[1],
        "\")`."
      ),
      paste0(
        "Possible values for `response` are ",
        datawizard::text_concatenate(responses, enclose = "`"),
        "."
      )
    )
  }
  response
}


.get_BIC <- function(x, estimator = "ML") {
  # check ML estimator
  if (missing(estimator) && inherits(x, "lmerMod")) {
    estimator <- "REML"
  }
  REML <- identical(estimator, "REML")

  if (inherits(x, "svyglm")) {
    # design-based BIC requires a maximal model, see `survey::BIC()`
    out <- NULL
  } else if (inherits(x, c("vgam", "vglm"))) {
    insight::check_if_installed("VGAM")
    out <- .adjust_ic_jacobian(x, VGAM::BIC(x))
  } else if (inherits(x, "bayesx")) {
    out <- .adjust_ic_jacobian(x, stats::BIC(x)[["BIC"]])
  } else {
    out <- .safe(
      stats::BIC(insight::get_loglikelihood(
        x,
        check_response = TRUE,
        REML = REML,
        verbose = FALSE
      ))
    )
    # when `get_loglikelihood()` does not work, `stats::BIC` sometimes still works (e.g., `fixest`)
    if (is.null(out)) {
      out <- .safe(stats::BIC(x))
    }
  }

  out
}


# recode numeric vector, so lowest value stats with 0
# factors are coerced to numeric
# `rms::lrm()` objects have class "glm" but store no fitted values, and
# `predict(type = "response")` is not supported. `insight::get_predicted()`
# returns predicted probabilities for binary lrm models.
.fitted_response <- function(model) {
  if (inherits(model, "lrm")) {
    as.vector(insight::get_predicted(model, verbose = FALSE))
  } else {
    stats::fitted(model)
  }
}


# The response as the model uses it. `insight::get_response()` returns the
# variables, for example `status` if the response is `status == 2`, while
# predictions and residuals refer to the computed response. With `data`, the
# response is computed for new data. A response with several columns is then a
# matrix.
.model_response <- function(model, data = NULL, verbose = FALSE) {
  # not `.safe()`, which lets errors through with `easystats_errors = TRUE`
  try_or_null <- function(code) tryCatch(code, error = function(e) NULL)
  out <- NULL

  model_formula <- try_or_null(insight::find_formula(model, verbose = FALSE)$conditional)
  if (is.call(try_or_null(model_formula[[2]]))) {
    out <- try_or_null(stats::model.response(
      if (is.null(data)) {
        stats::model.frame(model)
      } else {
        # the terms of the model include, for example, the mean for `scale(y)`
        stats::model.frame(stats::terms(model), data, na.action = stats::na.pass)
      }
    ))
    # classes without `model.frame()`, such as models from nlme and fixest
    if (is.null(out) && is.null(data)) {
      out <- try_or_null(stats::model.response(stats::model.frame(
        stats::update(model_formula, . ~ 1),
        insight::get_data(model, verbose = FALSE),
        na.action = stats::na.pass
      )))
    }
  }

  # plain variables, and responses with several columns, such as `cbind()`
  if (is.null(data) && (is.null(out) || !is.null(dim(out)))) {
    return(insight::get_response(model, verbose = verbose))
  }
  if (is.null(out)) {
    return(as.data.frame(data)[[insight::find_response(model)[1]]])
  }
  if (!is.null(dim(out))) {
    return(out)
  }

  # drop names and classes such as "pseries", but keep the levels of factors
  if (is.factor(out)) unname(out) else as.vector(out)
}


.recode_to_zero <- function(x) {
  # check if factor
  if (is.factor(x) || is.character(x)) {
    # try to convert to numeric
    x <- datawizard::to_numeric(x, dummy_factors = FALSE, preserve_levels = TRUE)
  }

  # retrieve lowest category
  minval <- min(x, na.rm = TRUE)
  x - minval
}


.get_sigma <- function(model, verbose = TRUE) {
  s <- insight::get_sigma(model, ci = NULL, verbose = verbose)
  if (is.null(s)) {
    NULL
  } else {
    as.numeric(s)
  }
}


# functions to check if necessary default argument was provided ------------

.is_model_valid <- function(model) {
  if (missing(model) || is.null(model)) {
    insight::format_error(
      "You must provide a model-object. Argument `model` cannot be missing or `NULL`."
    )
  }
}
