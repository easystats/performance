# prepare data for the homogeneity of variance plot from simulated quantile
# residuals ----------------------------------------------------------------

# For discrete outcomes with small counts, the mean of sqrt(|Pearson
# residual|) depends on the fitted values even for a correct model. Under a
# correct model, quantile residuals on the normal scale are standard normal
# and independent of the fitted values, so the reference line is flat.
# Returns `NULL` when the data cannot be built, so that the caller can fall
# back to `.model_diagnostic_homogeneity()`.
.model_diagnostic_homogeneity_simres <- function(model, simres = NULL) {
  if (!inherits(simres, "performance_simres")) {
    return(NULL)
  }

  fitted_values <- stats::fitted(model)
  if (!is.numeric(fitted_values) || !is.null(dim(fitted_values))) {
    return(NULL)
  }
  if (.has_constant_fitted(model, fitted_values)) {
    return(NULL)
  }

  z <- .safe(stats::residuals(
    simres,
    quantile_function = stats::qnorm,
    outlier_values = c(-7, 7)
  ))

  # make sure to handle padded NA rows when na.action = na.exclude
  fitted_values <- .fitted_rows(fitted_values, model)
  z <- .fitted_rows(z, model)

  if (is.null(z) || length(z) != length(fitted_values)) {
    return(NULL)
  }

  data.frame(
    x = as.numeric(fitted_values),
    y = sqrt(abs(as.numeric(z)))
  )
}


# homogeneity data for generalized linear models: simulated quantile
# residuals if `residual_type = "simulated"`, Pearson residuals otherwise.
# `qq` is the Q-Q data computed by the caller, or `NULL` if it was not
# requested. It holds the simulated residuals, which are reused.
.check_model_homogeneity_glm <- function(
  model,
  residual_type,
  qq = NULL,
  verbose = TRUE,
  ...
) {
  out <- NULL
  if (identical(residual_type, "simulated")) {
    simres <- qq
    if (is.null(simres)) {
      simres <- .safe(simulate_residuals(model, ...))
    }
    out <- .model_diagnostic_homogeneity_simres(model, simres)
  }
  if (is.null(out)) {
    out <- .model_diagnostic_homogeneity(model, verbose = verbose)
  }
  out
}
