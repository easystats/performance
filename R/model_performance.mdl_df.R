#' Performance of time series models from package fable
#'
#' Collects in-sample fit indices and accuracy measures of the models in a
#' `mable` (a model table of class `mdl_df`) created by [`fabletools::model()`].
#'
#' @param model A model table (`mable`) of class `mdl_df`.
#' @param verbose Toggle off warnings.
#' @param ... Arguments passed to or from other methods.
#'
#' @details The method combines the output of [`fabletools::glance()`] (e.g.
#' AIC, AICc, BIC, log-likelihood, sigma2) and [`fabletools::accuracy()`]
#' (e.g. ME, RMSE, MAE, MPE, MAPE, MASE, RMSSE, ACF1). Both are computed on
#' the training data. Columns that exist in both outputs (e.g. `MAE`) are
#' taken from `accuracy()`. List columns (e.g. AR roots) are dropped. The result
#' has one row per model and, if the mable contains keys, per key.
#'
#' @return A data frame with one row per model (and key) and one column per
#' index. The model name is in the `Model` column.
#'
#' @examplesIf all(insight::check_if_installed(c("fable", "tsibble"), quietly = TRUE))
#' library(fable)
#' m <- tsibble::as_tsibble(USAccDeaths) |>
#'   model(ets = ETS(value), snaive = SNAIVE(value))
#' model_performance(m)
#' @export
model_performance.mdl_df <- function(model, verbose = TRUE, ...) {
  insight::check_if_installed("fabletools")

  glanced <- as.data.frame(fabletools::glance(model))
  accuracy <- as.data.frame(fabletools::accuracy(model))

  # keys of the mable (e.g. grouping variables) and the model name
  model_cols <- attr(model, "model")
  keys <- c(setdiff(colnames(model), model_cols), ".model")
  keys <- intersect(keys, intersect(colnames(glanced), colnames(accuracy)))

  # drop list columns and the accuracy type, accuracy() wins for duplicates
  glanced <- glanced[, !vapply(glanced, is.list, logical(1L)), drop = FALSE]
  accuracy <- accuracy[, setdiff(colnames(accuracy), ".type"), drop = FALSE]
  glanced <- glanced[, !(colnames(glanced) %in% setdiff(colnames(accuracy), keys)), drop = FALSE]

  out <- merge(glanced, accuracy, by = keys, sort = FALSE)
  colnames(out)[colnames(out) == ".model"] <- "Model"
  out <- out[, c("Model", setdiff(colnames(out), "Model")), drop = FALSE]

  row.names(out) <- NULL
  class(out) <- c("performance_model", "data.frame")
  out
}
