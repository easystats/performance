#' @title Accuracy of predictions from model fit
#' @name performance_accuracy
#'
#' @description This function calculates the predictive accuracy of linear
#'    or logistic regression models.
#'
#' @param model A linear or logistic regression model. A mixed-effects model is
#'   also accepted.
#' @param k The number of folds for the k-fold cross-validation.
#' @param method Character string, indicating whether cross-validation
#'   (`method = "cv"`) or bootstrapping (`method = "boot"`) is used to
#'   compute the accuracy values.
#' @param n Number of bootstrap-samples.
#' @param verbose Toggle warnings.
#' @param metric Score for linear models. `"correlation"` uses Pearson
#'   correlation, and `"r2"` uses held-out R2 with `method = "cv"`. The default
#'   (`NULL`) selects Pearson correlation for linear models and AUC for logistic
#'   models.
#' @inheritParams performance_pcp
#'
#' @return A list containing the mean score (`Accuracy`), its standard deviation
#'   across resamples (`SE`), the interval level and empirical limits
#'   (`CI`, `CI_low`, `CI_high`), and the score used (`Method`).
#'
#' @details With `metric = "r2"`, each cross-validation fold uses the sum of
#'   squared prediction errors and the sum of squared deviations from the
#'   observed response mean in the test fold. The score is one minus the ratio
#'   of these sums, so negative held-out R2 is possible. Summaries use folds
#'   with finite scores. Folds with constant responses have undefined R2.
#'
#' @seealso [performance_cv()] for R2 computed from pooled fold predictions.
#'
#' @examples
#' model <- lm(mpg ~ wt + cyl, data = mtcars)
#' performance_accuracy(model)
#' performance_accuracy(model, metric = "r2")
#'
#' model <- glm(vs ~ wt + mpg, data = mtcars, family = "binomial")
#' performance_accuracy(model)
#' @export
performance_accuracy <- function(
  model,
  method = "cv",
  k = 5,
  n = 1000,
  ci = 0.95,
  verbose = TRUE,
  metric = NULL
) {
  method <- insight::validate_argument(method, c("cv", "boot"))

  # Refitting may look up an original formula argument named `formula`.
  formula <- stats::formula(model) # nolint: object_overwrite_linter.

  # get name of response
  resp.name <- insight::find_response(model)

  # model data, for cross validation
  model_data <- insight::get_data(model, verbose = FALSE)

  info <- insight::model_info(model, verbose = verbose)

  if (!is.null(metric)) {
    metric <- insight::validate_argument(metric, c("correlation", "r2"))
    if (!info$is_linear) {
      insight::format_error("`metric` is available for linear models.")
    }
  }
  use_r2 <- identical(metric, "r2")
  if (use_r2 && method != "cv") {
    insight::format_error('`metric = "r2"` requires `method = "cv"`.')
  }

  # accuracy for linear models
  if (info$is_linear) {
    # check if bootstrapping or cross validation is requested
    if (method == "boot") {
      # accuracy linear models with bootstrapping

      bootstr <- replicate(n, sample(nrow(model_data), replace = TRUE), simplify = FALSE)

      models <- lapply(bootstr, function(.x) {
        utils::capture.output({
          model_upd <- stats::update(model, data = model_data[.x, ])
        })
        # stats::lm(formula, data = model_data[.x, ])
        model_upd
      })

      predictions <- Map(
        function(.x, .y) {
          stats::predict(.y, newdata = model_data[.x, ])
        },
        bootstr,
        models
      )

      response <- lapply(bootstr, function(.x) {
        as.data.frame(model_data[.x, ])[[resp.name]]
      })
    } else {
      # accuracy linear models with cross validation

      cv <- .crossv_kfold(model_data, k = k)

      models <- lapply(cv, function(.x) {
        utils::capture.output({
          model_upd <- stats::update(model, data = model_data[.x$train, ])
        })
        model_upd
        # stats::lm(formula, data = model_data[.x$train, ])
      })

      predictions <- Map(
        function(.x, .y) {
          stats::predict(.y, newdata = model_data[.x$test, ])
        },
        cv,
        models
      )

      response <- lapply(cv, function(.x) {
        as.data.frame(model_data[.x$test, ])[[resp.name]]
      })
    }

    if (use_r2) {
      measure <- "Cross-validated R2"
      accuracy <- vapply(
        seq_along(predictions),
        function(i) .performance_accuracy_r2(predictions[[i]], response[[i]]),
        numeric(1L)
      )
    } else {
      measure <- "Correlation between observed and predicted"
      accuracy <- simplify2array(
        Map(stats::cor, predictions, response, use = "pairwise.complete.obs"),
        higher = FALSE
      )
    }
  } else if (info$is_binomial) {
    measure <- "Area under Curve"

    # check if bootstrapping or cross validation is requested
    if (method == "boot") {
      # accuracy linear models with bootstrapping

      bootstr <- replicate(n, sample(nrow(model_data), replace = TRUE), simplify = FALSE)

      models <- lapply(bootstr, function(.x) {
        utils::capture.output({
          model_upd <- stats::update(model, data = model_data[.x, ])
        })
        # stats::glm(formula, data = model_data[.x, ], family = stats::binomial(link = "logit"))
        model_upd
      })

      predictions <- Map(
        function(.x, .y) {
          stats::predict(.y, newdata = model_data[.x, ], type = "link")
        },
        bootstr,
        models
      )

      response <- lapply(bootstr, function(.x) {
        .recode_to_zero(as.data.frame(model_data[.x, ])[[resp.name]])
      })

      accuracy <- simplify2array(
        Map(
          function(.x, .y) {
            roc <- performance_roc(x = .x, predictions = .y)
            bayestestR::area_under_curve(roc$Specificity, roc$Sensitivity)
          },
          response,
          predictions
        ),
        higher = FALSE
      )
    } else {
      # accuracy linear models with cross validation
      cv <- .crossv_kfold(model_data, k = k)

      models <- lapply(cv, function(.x) {
        utils::capture.output({
          model_upd <- stats::update(model, data = model_data[.x$train, ])
        })
        model_upd
        # stats::glm(formula, data = model_data[.x$train, ], family = stats::binomial(link = "logit"))
      })

      predictions <- Map(
        function(.x, .y) {
          stats::predict(.y, newdata = model_data[.x$test, ], type = "link")
        },
        cv,
        models
      )

      response <- lapply(cv, function(.x) {
        .recode_to_zero(as.data.frame(model_data[.x$test, ])[[resp.name]])
      })

      accuracy <- simplify2array(
        Map(
          function(.x, .y) {
            roc <- performance_roc(x = .x, predictions = .y)
            bayestestR::area_under_curve(roc$Specificity, roc$Sensitivity)
          },
          response,
          predictions
        ),
        higher = FALSE
      )
    }

    if (anyNA(accuracy)) {
      m <- ifelse(method == "cv", "cross-validated", "bootstrapped")
      if (verbose) {
        insight::format_alert(
          paste0("Some of the ", m, " samples were not eligible for calculating AUC.")
        )
      }
    }
  } else {
    if (verbose) {
      insight::format_warning(
        paste0("Models of class '", class(model)[1], "' are not supported.")
      )
    }
    return(NULL)
  }

  # return mean value of accuracy
  structure(
    class = "performance_accuracy",
    list(
      Accuracy = mean(accuracy, na.rm = TRUE),
      SE = stats::sd(accuracy, na.rm = TRUE),
      CI = ci,
      CI_low = as.vector(stats::quantile(accuracy, 1 - ((1 + ci) / 2), na.rm = TRUE)),
      CI_high = as.vector(stats::quantile(accuracy, (1 + ci) / 2, na.rm = TRUE)),
      Method = measure
    )
  )
}


# methods --------------------------

#' @export
as.data.frame.performance_accuracy <- function(x, row.names = NULL, ...) {
  data.frame(
    Accuracy = x$Accuracy,
    SE = x$SE,
    CI = x$CI,
    CI_low = x$CI_low,
    CI_high = x$CI_high,
    Method = x$Method,
    stringsAsFactors = FALSE,
    row.names = row.names,
    ...
  )
}


#' @export
print.performance_accuracy <- function(x, ...) {
  # headline
  insight::print_color("# Accuracy of Model Predictions\n\n", "blue")

  # statistics
  cat(sprintf(
    "Accuracy (%i%% CI): %.2f%% [%.2f%%, %.2f%%]\nMethod: %s\n",
    round(100 * x$CI),
    100 * x$Accuracy,
    100 * x$CI_low,
    100 * x$CI_high,
    x$Method
  ))

  invisible(x)
}


# utilities ------------------------

.performance_accuracy_r2 <- function(predicted, observed) {
  valid <- is.finite(predicted) & is.finite(observed)
  predicted <- predicted[valid]
  observed <- observed[valid]

  total <- sum((observed - mean(observed))^2)
  error <- sum((observed - predicted)^2)
  if (total == 0 || !is.finite(total) || !is.finite(error)) {
    return(NA_real_)
  }
  score <- 1 - error / total
  if (!is.finite(score)) {
    return(NA_real_)
  }
  score
}

.crossv_kfold <- function(model_data, k = 5) {
  n <- nrow(model_data)
  folds <- sample(rep_len(1:k, n))
  idx <- seq_len(n)
  fold_idx <- split(idx, folds)
  fold <- function(test) {
    list(train = setdiff(idx, test), test = test)
  }
  lapply(fold_idx, fold)
}
