#' @exportS3Method residuals iv_robust
residuals.iv_robust <- function(object, ...) {
  datawizard::to_numeric(
    .model_response(object),
    dummy_factors = FALSE,
    preserve_levels = TRUE
  ) -
    object$fitted.values
}
