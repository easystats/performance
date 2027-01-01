#' @title Cross-validated model performance
#' @name performance_cv
#'
#' @description This function cross-validates regression models in a
#'   user-supplied new sample or by using holdout (train-test), k-fold, or
#'   leave-one-out cross-validation.
#'
#' @param model A regression model.
#' @param data Optional. A data frame containing the same variables as `model`
#'   that will be used as the cross-validation sample.
#' @param method Character string, indicating the cross-validation method to use:
#'   whether holdout (`"holdout"`, aka train-test), k-fold (`"k_fold"`), or
#'   leave-one-out (`"loo"`). If `data` is supplied, this argument is ignored.
#' @param metrics Can be `"all"`, `"common"` or a character vector of metrics to
#'   be computed (some of `"MSE"`, `"RMSE"`, `"R2"`, `"Deviance"`). `"common"`
#'   computes R2 and RMSE. `"Deviance"` is the mean deviance of held-out
#'   observations and is available for `glm` models. For non-Gaussian `glm`
#'   models, `"all"` returns MSE, RMSE and deviance, and `"common"` returns
#'   RMSE and deviance. MSE and RMSE are computed on the response scale.
#' @param prop If `method = "holdout"`, what proportion of the sample to hold
#'   out as the test sample?
#' @param k If `method = "k_fold"`, the number of folds to use.
#' @param stack Logical. If `method = "k_fold"`, should performance be computed
#'   by stacking residuals from each holdout fold and calculating each metric on
#'   the stacked data (`TRUE`, default) or should performance be computed by
#'   calculating metrics within each holdout fold and averaging performance
#'   across each fold (`FALSE`)?
#' @param verbose Toggle warnings.
#' @param ... Not used.
#'
#' @return A data frame with columns for each metric requested, as well as `k`
#'   if `method = "holdout"` and the `Method` used for cross-validation. If
#'   `method = "holdout"` and `stack = TRUE`, the standard error (standard
#'   deviation across holdout folds) for each metric is also included.
#'
#' @examples
#' model <- lm(mpg ~ wt + cyl, data = mtcars)
#' performance_cv(model)
#'
#' @export
performance_cv <- function(
  model,
  data = NULL,
  method = "holdout",
  metrics = "all",
  prop = 0.30,
  k = 5,
  stack = TRUE,
  verbose = TRUE,
  ...
) {
  # 1. Parse and standardize requested metrics
  is_glm <- inherits(model, "glm")
  is_nongaussian <- is_glm && !.is_gaussian_family(model)
  metrics <- .performance_cv_metrics(metrics, is_glm, is_nongaussian)

  # 2. Validate cross-validation method (ignored if external data is provided)
  if (is.null(data)) {
    method <- insight::validate_argument(method, c("holdout", "k_fold", "loo"))
  }

  # 3. Model compatibility checks
  if (!is.null(data) && inherits(model, "BFBayesFactor")) {
    insight::format_error("Models of class 'BFBayesFactor' not yet supported.")
  }

  # Extract foundational model information using insight
  resp.name <- insight::find_response(model)
  model_data <- insight::get_data(model, verbose = FALSE)
  info <- insight::model_info(model, verbose = verbose)
  out <- NULL

  if (!info$is_linear && !is_glm) {
    insight::format_error("Only linear models and generalized linear models (`glm`) currently supported.")
  }
  use_deviance <- "Deviance" %in% metrics
  # binary factor responses of glm models are coded 0/1 (first level = 0)
  to_num <- function(y) y
  if (is_nongaussian) {
    if (length(resp.name) != 1 || !resp.name %in% colnames(model_data)) {
      insight::format_error(
        "`glm` models need a response that is a single column of the model data."
      )
    }
    resp_ref <- .model_response(model)
    if (is.factor(resp_ref)) {
      resp_ref <- levels(resp_ref)[1]
      to_num <- function(y) if (is.factor(y)) as.numeric(y != resp_ref) else y
    }
  }

  # 4. Core CV logic (currently restricted to linear models)
  # Branch A: Out-of-sample prediction (external data provided)
  if (!is.null(data)) {
    method <- "holdout"
    stack <- TRUE # Stacking is implicit for a single test set
    test_resp <- to_num(.model_response(model, data))
    test_pred <- insight::get_predicted(model, ci = NULL, data = data)
    test_resd <- test_resp - test_pred

    # Branch B: Standard Holdout (Train-Test Split)
  } else if (method == "holdout") {
    # Sample indices for the training set based on 'prop'
    train_i <- sample.int(
      nrow(model_data),
      size = round((1 - prop) * nrow(model_data)),
      replace = FALSE
    )

    # Re-fit model on training data and predict on the holdout (test) data
    model_upd <- stats::update(model, data = model_data[train_i, ])
    test_resp <- to_num(.model_response(model_upd, model_data[-train_i, ]))
    test_pred <- insight::get_predicted(
      model_upd,
      ci = NULL,
      data = model_data[-train_i, ]
    )
    test_resd <- test_resp - test_pred

    # Branch C: Leave-One-Out (LOO) shortcut for least-squares models
  } else if (method == "loo" && !use_deviance && .loo_hat_shortcut_is_exact(model)) {
    # Shortcut for exact LOO MSE using hat values (leverage), avoiding the
    # need to refit the model N times. Exact only when the fit is a linear
    # smoother whose hat matrix does not depend on y (see helper below).
    model_response <- .model_response(model)
    MSE <- mean(
      insight::get_residuals(model, weighted = TRUE)^2 / (1 - stats::hatvalues(model))^2
    )
    RMSE <- sqrt(MSE)
    # fmt: skip
    R2 <- 1 - MSE / (mean(model_response^2, na.rm = TRUE) - mean(model_response, na.rm = TRUE)^2)
    out <- data.frame(MSE = MSE, RMSE = RMSE, R2 = R2)

    # Branch D: K-Fold CV (or explicit LOO for non-linear/Bayesian models)
  } else {
    if (method == "loo") {
      if (info$is_bayesian && verbose) {
        insight::format_alert(
          "Simple LOO cross-validation can be very slow for MCMC models.",
          "Try loo::loo() instead."
        )
      }
      stack <- TRUE
      k <- nrow(model_data) # LOO is just k-fold where k = N
    }

    # Catch misconfigured k values
    if (k > nrow(model_data)) {
      insight::format_alert(
        "Requested number of folds (k) larger than the sample size.",
        "'k' set equal to the sample size (leave-one-out [LOO])."
      )
      k <- nrow(model_data)
    }

    # Generate fold indices and re-fit the model across all folds
    cv_folds <- .crossv_kfold(model_data, k = k)
    models_upd <- lapply(cv_folds, function(.x) {
      stats::update(model, data = model_data[.x$train, ])
    })

    # Extract predictions and actual responses for each fold
    test_pred <- Map(
      function(.x, .y) {
        insight::get_predicted(.y, ci = NULL, data = model_data[.x$test, ])
      },
      cv_folds,
      models_upd
    )
    test_resp <- Map(
      function(.x, .y) .model_response(.y, model_data[.x$test, ]),
      cv_folds,
      models_upd
    )
  }

  # 5. Aggregate Metrics (Stacking vs Averaging)

  # Skip aggregation if the fast LOO approximation already computed 'out'
  if (is.null(out)) {
    test_resp <- if (is.list(test_resp)) lapply(test_resp, to_num) else to_num(test_resp)
    dev_fun <- if (use_deviance) stats::family(model)$dev.resids
    if (isTRUE(stack)) {
      # Pool all fold predictions/residuals together to calculate one global metric
      test_resp <- unlist(test_resp)
      test_pred <- unlist(test_pred)
      test_resd <- test_resp - test_pred

      MSE <- mean(test_resd^2, na.rm = TRUE)
      RMSE <- sqrt(MSE)
      R2 <- 1 - MSE / mean((test_resp - mean(test_resp, na.rm = TRUE))^2, na.rm = TRUE)
      out <- data.frame(MSE = MSE, RMSE = RMSE, R2 = R2)
      if (use_deviance) {
        out$Deviance <- mean(dev_fun(test_resp, test_pred, rep(1, length(test_resp))))
      }
    } else {
      # Calculate metrics *within* each fold, then average the results
      test_resd <- Map(
        function(.x, .y) {
          .x - .y
        },
        test_resp,
        test_pred
      )

      MSEs <- sapply(test_resd, function(x) mean(x^2, na.rm = TRUE))
      RMSEs <- sqrt(MSEs)
      resp_vars <- sapply(test_resp, function(x) {
        mean((x - mean(x, na.rm = TRUE))^2, na.rm = TRUE)
      })
      R2s <- 1 - MSEs / resp_vars

      out <- data.frame(
        MSE = mean(MSEs),
        MSE_SE = stats::sd(MSEs),
        RMSE = mean(RMSEs),
        RMSE_SE = stats::sd(RMSEs),
        R2 = mean(R2s),
        R2_SE = stats::sd(R2s)
      )
      if (use_deviance) {
        devs <- unlist(Map(
          function(y, mu) mean(dev_fun(y, mu, rep(1, length(y)))),
          test_resp,
          test_pred
        ))
        out$Deviance <- mean(devs)
        out$Deviance_SE <- stats::sd(devs)
      }
    }
  }

  # 6. Format Final Output
  # Filter the data frame to include only the requested metrics
  out <- out[, colnames(out) %in% c(metrics, paste0(metrics, "_SE")), drop = FALSE]

  attr(out, "method") <- method
  attr(out, "k") <- if (method == "k_fold") k
  attr(out, "prop") <- if (method == "holdout") prop

  class(out) <- c("performance_cv", "data.frame")
  out
}

.performance_cv_metrics <- function(metrics, is_glm, is_nongaussian) {
  # glm models with non-Gaussian families have no R2 on the response scale
  supported <- if (is_nongaussian) {
    c("MSE", "RMSE", "Deviance")
  } else if (is_glm) {
    c("MSE", "RMSE", "R2", "Deviance")
  } else {
    c("MSE", "RMSE", "R2")
  }
  if (all(metrics == "all")) {
    metrics <- setdiff(supported, if (!is_nongaussian && is_glm) "Deviance")
  } else if (all(metrics == "common")) {
    metrics <- intersect(c("RMSE", "R2"), supported)
    if (is_nongaussian) metrics <- c(metrics, "Deviance")
  } else {
    matches <- match(tolower(metrics), tolower(supported))
    metrics <- stats::setNames(supported[matches], metrics)
  }

  # Warn user about requested metrics that aren't implemented yet
  missing_metrics <- names(metrics)[is.na(metrics)]
  metrics <- unname(metrics)
  if (length(missing_metrics)) {
    insight::format_error(
      paste0(
        "Metric",
        ifelse(length(missing_metrics) > 1, "s '", " '"),
        paste(missing_metrics, collapse = "', '"),
        "' not yet supported."
      )
    )
  }

  metrics
}

.is_gaussian_family <- function(model) {
  identical(stats::family(model)$family, "gaussian")
}

# The identity e_loo = e / (1 - h) holds only when the fitted values are a
# fixed linear function of y, i.e. ordinary or weighted least squares. For
# mixed models, the hat values condition on variance parameters estimated with
# y_i included (which makes the shortcut optimistic), and for robust or
# non-identity-link fits on IRLS weights that depend on y_i. Such models are
# refitted instead.
.loo_hat_shortcut_is_exact <- function(model) {
  if (identical(class(model), "lm")) {
    return(TRUE)
  }
  identical(class(model), c("glm", "lm")) &&
    stats::family(model)$family == "gaussian" &&
    stats::family(model)$link == "identity"
}

# TODO: implement performance::log_lik() function for deviance/elpd metrics ...

# methods ----------------------------------

#' @export
print.performance_cv <- function(x, digits = 2, ...) {
  method <- switch(
    attr(x, "method"),
    holdout = paste0(
      insight::format_value(attr(x, "prop"), as_percent = TRUE, digits = 0),
      " holdout"
    ),
    k_fold = paste0(attr(x, "k"), "-fold"),
    loo = "leave-one-out [LOO]"
  )

  formatted_table <- format(
    x = x,
    digits = digits,
    format = "text",
    ...
  )
  cat(insight::export_table(
    x = formatted_table,
    digits = digits,
    format = "text",
    caption = c(
      paste0(
        "# Cross-validation performance (",
        method,
        " method)"
      ),
      "blue"
    ),
    ...
  ))
  invisible(x)
}
