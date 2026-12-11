#' Performance of random forest regression models
#'
#' Computes out-of-bag performance indices of regression models fitted with
#' [`randomForest::randomForest()`].
#'
#' @param model A regression model of class `randomForest`.
#' @param metrics Can be `"all"` or a character vector with one or more of
#'   `"R2"`, `"RMSE"`, `"MSE"`, `"MAE"`.
#' @param verbose Toggle off warnings.
#' @param ... Arguments passed to or from other methods.
#'
#' @details Random forests have no likelihood, so AIC, BIC or a likelihood
#' based R2 are not available. All indices are computed from the out-of-bag
#' predictions that `randomForest()` stores in the model object, i.e. every
#' observation is predicted only by trees that did not use it for training.
#' `R2` is `1 - SSE / SST` and equals the `rsq` value of `randomForest()`.
#' It can be negative. Classification forests are not supported.
#'
#' @return A data frame (with one row) and one column per index.
#'
#' @examplesIf insight::check_if_installed("randomForest", quietly = TRUE)
#' set.seed(123)
#' model <- randomForest::randomForest(mpg ~ ., data = mtcars)
#' model_performance(model)
#' @export
model_performance.randomForest <- function(model, metrics = "all", verbose = TRUE, ...) {
  if (!identical(model$type, "regression")) {
    insight::format_error(
      "`model_performance()` supports only regression models of class `randomForest`."
    )
  }

  all_metrics <- c("R2", "RMSE", "MSE", "MAE")
  if (identical(metrics, "all")) {
    metrics <- all_metrics
  } else {
    metrics <- match.arg(toupper(metrics), all_metrics, several.ok = TRUE)
  }

  # out-of-bag predictions and the observed response
  resid <- model$y - model$predicted
  mse <- mean(resid^2, na.rm = TRUE)

  out <- data.frame(
    R2 = 1 - sum(resid^2, na.rm = TRUE) / sum((model$y - mean(model$y))^2, na.rm = TRUE),
    RMSE = sqrt(mse),
    MSE = mse,
    MAE = mean(abs(resid), na.rm = TRUE)
  )[, metrics, drop = FALSE]

  row.names(out) <- NULL
  class(out) <- c("performance_model", class(out))
  out
}
