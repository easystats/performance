#' @export
model_performance.gamm4 <- function(
  model,
  metrics = "all",
  estimator = "ML",
  verbose = TRUE,
  ...
) {
  if (any(tolower(metrics) == "log_loss")) {
    metrics[tolower(metrics) == "log_loss"] <- "LOGLOSS"
  }

  all_metrics <- c("AIC", "AICc", "BIC", "R2", "RMSE", "SIGMA")

  if (all(metrics == "all")) {
    metrics <- all_metrics
  } else if (all(metrics == "common")) {
    metrics <- c("AIC", "BIC", "R2", "RMSE")
  }

  metrics <- .check_bad_metrics(metrics, all_metrics, verbose)

  # the smooth terms are random effects of the mixed model component
  mixed_model <- if (inherits(model, "gamm4")) model$mer else model$lme

  out <- list()

  if ("AIC" %in% toupper(metrics)) {
    out$AIC <- performance_aic(mixed_model, estimator = estimator)
  }

  if ("AICC" %in% toupper(metrics)) {
    out$AICc <- .safe(performance_aicc(mixed_model, estimator = estimator))
  }

  if ("BIC" %in% toupper(metrics)) {
    out$BIC <- .get_BIC(mixed_model, estimator = estimator)
  }

  if ("R2" %in% toupper(metrics)) {
    rsq <- suppressWarnings(r2(model, verbose = FALSE))
    if (!is.null(rsq) && !all(is.na(rsq))) {
      out <- c(out, rsq)
    }
  }

  if ("RMSE" %in% toupper(metrics)) {
    out$RMSE <- performance_rmse(model, verbose = verbose)
  }

  if ("SIGMA" %in% toupper(metrics)) {
    out$Sigma <- .get_sigma(model, verbose = verbose)
  }

  out <- as.data.frame(out)
  row.names(out) <- NULL
  class(out) <- c("performance_model", class(out))

  out
}

#' @export
model_performance.gamm <- model_performance.gamm4
