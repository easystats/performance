#' Performance of multivariate adaptive regression splines and stepwise models
#'
#' Compute indices of model performance for models from package *earth*
#' (`earth::earth()`) and for results of `StepReg::stepwise()`.
#'
#' @param model A model of class `earth`, or an object returned by
#' `StepReg::stepwise()`.
#' @param metrics Can be `"all"` or a character vector of metrics to be
#' computed. For `earth` models, available metrics are `"GCV"`, `"RSS"`,
#' `"R2"`, `"R2_GCV"` and `"RMSE"`. For `StepReg` objects, `metrics` is passed
#' to [`model_performance()`] of the selected models.
#' @param verbose Toggle off warnings.
#' @param ... Arguments passed to [`model_performance()`] of the selected
#' models (`StepReg` objects only).
#'
#' @return A data frame with the requested indices. For `StepReg` objects, the
#' data frame has one row per selection strategy and selection metric, in the
#' columns `Strategy` and `Metric`.
#'
#' @details For `earth` models, the indices are taken from the fitted object
#' (`rss`, `gcv`, `rsq`, `grsq`):
#'
#' - **GCV**: Generalized cross-validation score of the selected model.
#'
#' - **RSS**: Residual sum of squares of the selected model.
#'
#' - **R2**: Proportion of variance explained by the selected model.
#'
#' - **R2_GCV**: Generalized *R2*, which is computed from the GCV score instead
#'   of the residual sum of squares and penalizes the model complexity.
#'
#' - **RMSE**: Root mean squared error.
#'
#' Models with several responses are not supported. For models fitted with a
#' `glm` argument, the indices refer to the underlying `earth` model, not to the
#' generalized linear model.
#'
#' @examplesIf require("earth", quietly = TRUE)
#' model <- earth::earth(Volume ~ ., data = trees)
#' model_performance(model)
#' r2(model)
#' @examplesIf require("StepReg", quietly = TRUE)
#' fit <- StepReg::stepwise(
#'   mpg ~ .,
#'   data = mtcars,
#'   type = "linear",
#'   strategy = c("forward", "backward"),
#'   metric = c("AIC", "BIC")
#' )
#' model_performance(fit)
#' @export
model_performance.earth <- function(model, metrics = "all", verbose = TRUE, ...) {
  if (NCOL(model$residuals) > 1) {
    insight::format_error("Models with more than one response are not supported.")
  }

  all_metrics <- c("GCV", "RSS", "R2", "R2_GCV", "RMSE")
  if (all(metrics == "all")) {
    metrics <- all_metrics
  }
  metrics <- toupper(metrics)
  metrics <- .check_bad_metrics(metrics, all_metrics, verbose)

  out <- list(
    GCV = model$gcv,
    RSS = model$rss,
    R2 = model$rsq,
    R2_GCV = model$grsq,
    RMSE = sqrt(model$rss / NROW(model$residuals))
  )
  out <- as.data.frame(lapply(out[metrics], as.numeric))
  row.names(out) <- NULL
  class(out) <- c("performance_model", class(out))
  out
}


#' @export
model_performance.StepReg <- function(model, metrics = "all", verbose = TRUE, ...) {
  # results are stored in one list per selection strategy, which contains the
  # selected model for each selection metric
  skip <- c("argument", "variable", "performance", "overview", "detail")
  strategies <- setdiff(names(model), skip)

  out <- list()
  for (strategy in strategies) {
    for (selection_metric in names(model[[strategy]])) {
      perf <- model_performance(
        model[[strategy]][[selection_metric]],
        metrics = metrics,
        verbose = verbose,
        ...
      )
      out <- c(
        out,
        list(cbind(
          data.frame(Strategy = strategy, Metric = selection_metric),
          as.data.frame(perf)
        ))
      )
    }
  }

  out <- do.call(rbind, out)
  row.names(out) <- NULL
  class(out) <- c("performance_model", "data.frame")
  out
}
